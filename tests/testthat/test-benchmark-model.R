# benchmark_model() builds the model's real Stan program and data through bmm,
# and fits nothing: a recording `.fitter` and a stand-in `.metrics` take the
# place of cmdstanr.

small_design <- list(n_subjects = 3L, n_trials = 50L)

mixture2p_plan <- function(...) {
  skip_if_no_bmm_model("mixture2p")
  skip_if_not_installed("brms")
  validation_plan("mixture2p", seed = 7, ...)
}

# rows for benchmark_gate(): one current and one reference run per pair of
# `metric`, with
# the reference's cost 100 and the current cost 100 times the given ratio
gate_input <- function(ratios, reference = TRUE, converged = TRUE,
                       metric = "us_per_gradient") {
  pairs <- seq_along(ratios)
  rows <- tibble::tibble(
    implementation = "current:1", pair = pairs, warmup_run = FALSE,
    converged = converged, error = ""
  )
  rows[[metric]] <- 100 * ratios
  implementations <- tibble::tibble(
    implementation = "current:1", role = "current", threads = 1L,
    grainsize = NA_integer_, code_hash = "a", n_parameters = 4L, note = ""
  )
  if (reference) {
    reference_rows <- tibble::tibble(
      implementation = "reference:1", pair = pairs, warmup_run = FALSE,
      converged = TRUE, error = ""
    )
    reference_rows[[metric]] <- 100
    rows <- dplyr::bind_rows(rows, reference_rows)
    implementations <- dplyr::bind_rows(implementations, tibble::tibble(
      implementation = "reference:1", role = "reference", threads = 1L,
      grainsize = NA_integer_, code_hash = "b", n_parameters = 4L, note = ""
    ))
  }
  summary <- tibble::tibble(
    implementation = implementations$implementation,
    n_runs = length(ratios),
    n_not_converged = c(sum(!converged), integer(nrow(implementations) - 1L))
  )
  structure(
    rows,
    class = c("bmmtools_benchmark", "tbl_df", "tbl", "data.frame"),
    record = list(implementations = implementations, summary = summary)
  )
}

# the gate

test_that("the gate's ratio, spread and pass probability are as defined", {
  ratios <- c(1.10, 1.15, 1.20)
  logs <- log(ratios)
  half <- stats::qt(0.975, df = 2) * stats::sd(logs) / sqrt(3)
  for (bar in c(1.2, 1.1)) {
    gate <- benchmark_gate(gate_input(ratios), bar = bar)
    expect_equal(gate$ratio, exp(mean(logs)), info = bar)
    expect_equal(gate$ci_low, exp(mean(logs) - half), info = bar)
    expect_equal(gate$ci_high, exp(mean(logs) + half), info = bar)
    expect_equal(gate$sigma_log, stats::sd(logs), info = bar)
    expect_identical(gate$n_pairs, 3L, info = bar)
    expect_equal(
      gate$p_pass_unchanged,
      stats::pnorm(log(bar) / (stats::sd(logs) / sqrt(3))),
      info = bar
    )
    expect_identical(gate$bar, bar, info = bar)
  }
  expect_true(benchmark_gate(gate_input(ratios), bar = 1.2)$pass)
  expect_false(benchmark_gate(gate_input(ratios), bar = 1.1)$pass)
})

test_that("one pair, or no spread at a bar of 1, gives no pass probability", {
  # one pair has no spread; two equal pairs have spread 0, and log(1) / 0 is
  # not a probability; at a bar of 1.2 the same zero spread gives pnorm(Inf)
  cases <- list(
    one_pair = list(ratios = 1.1, bar = 1.2, p = NA_real_, sigma = NA_real_),
    flat_at_1 = list(ratios = c(1, 1), bar = 1, p = NA_real_, sigma = 0),
    flat_at_1.2 = list(ratios = c(1, 1), bar = 1.2, p = 1, sigma = 0)
  )
  for (case in names(cases)) {
    gate <- benchmark_gate(
      gate_input(cases[[case]]$ratios),
      bar = cases[[case]]$bar
    )
    expect_identical(gate$p_pass_unchanged, cases[[case]]$p, info = case)
    expect_identical(gate$sigma_log, cases[[case]]$sigma, info = case)
  }
  gate <- benchmark_gate(gate_input(1.1))
  expect_equal(gate$ratio, 1.1)
  expect_identical(gate$ci_method, "single pair")
  expect_true(gate$pass)
})

test_that("a rate passes at or above 1 / bar, a cost at or below bar", {
  # bar 1.25: a cost passes at a ratio of at most 1.25, a rate at a ratio of at
  # least 0.8; each case sits at least 0.01 from its boundary
  rate <- "ess_bulk_per_chain_sec_sampling"
  cases <- list(
    rate_halved = list(metric = rate, ratio = 0.5, pass = FALSE),
    rate_up_20 = list(metric = rate, ratio = 1.2, pass = TRUE),
    rate_inside = list(metric = rate, ratio = 0.81, pass = TRUE),
    rate_outside = list(metric = rate, ratio = 0.79, pass = FALSE),
    cost_inside = list(metric = "us_per_gradient", ratio = 1.24, pass = TRUE),
    cost_outside = list(metric = "us_per_gradient", ratio = 1.26, pass = FALSE),
    cost_halved = list(metric = "us_per_gradient", ratio = 0.5, pass = TRUE)
  )
  for (case in names(cases)) {
    metric <- cases[[case]]$metric
    gate <- benchmark_gate(
      gate_input(cases[[case]]$ratio, metric = metric),
      bar = 1.25, metric = metric
    )
    expect_equal(gate$ratio, cases[[case]]$ratio, info = case)
    expect_identical(gate$pass, cases[[case]]$pass, info = case)
    expect_identical(
      grepl("at least 1 / bar", gate$note), metric == rate,
      info = case
    )
  }
})

test_that("a rate's pass probability mirrors a cost's", {
  # an unchanged rate passes when its mean log ratio is at least -log(bar), so
  # P(pass) = 1 - pnorm(-log(bar) / se) = pnorm(log(bar) / se), with
  # se = sd / sqrt(n)
  ratios <- c(0.9, 1.0, 1.1)
  se <- stats::sd(log(ratios)) / sqrt(3)
  gate <- benchmark_gate(
    gate_input(ratios, metric = "ess_tail_per_chain_sec_sampling"),
    metric = "ess_tail_per_chain_sec_sampling", bar = 1.2
  )
  expect_equal(gate$p_pass_unchanged, 1 - stats::pnorm(-log(1.2) / se))
})

test_that("a run too noisy to judge is warned about", {
  # sd of the log ratios 0.29 over two pairs: pnorm(log(1.2) / (0.29 / sqrt(2)))
  # is 0.81
  expect_warning(
    gate <- benchmark_gate(gate_input(c(1.0, 1.5))),
    "too noisy"
  )
  expect_lt(gate$p_pass_unchanged, 0.99)
})

test_that("without a reference the gate does not judge", {
  gate <- benchmark_gate(gate_input(c(1.1, 1.2), reference = FALSE))
  expect_identical(gate$pass, NA)
  expect_match(gate$note, "no published reference")
})

test_that("the gate names runs that did not converge", {
  gate <- benchmark_gate(gate_input(
    c(1.1, 1.15, 1.2),
    converged = c(FALSE, TRUE, FALSE)
  ))
  expect_match(gate$note, "2 of 6 recorded runs did not converge")
})

test_that("benchmark_gate() refuses what it cannot judge", {
  expect_error(benchmark_gate(tibble::tibble(a = 1)), "benchmark_model")
  expect_error(benchmark_gate(gate_input(1.1), bar = -1), "bar")
  expect_error(benchmark_gate(gate_input(1.1), ci_level = 1), "ci_level")
  # not a column, a column that is neither cost nor rate, a cost the rows do not
  # carry, and the compile time, one measurement repeated on every round
  for (metric in list("nope", "implementation", "wall_seconds", 1)) {
    expect_error(
      benchmark_gate(gate_input(1.1), metric = metric),
      "metric.*cost or a rate",
      info = format(metric)
    )
  }
  compiled <- gate_input(c(1.1, 1.2), metric = "compile_seconds")
  expect_error(
    benchmark_gate(compiled, metric = "compile_seconds"),
    "metric.*cost or a rate"
  )
})

# the benchmark

test_that("round r fits every implementation at seed + r - 1, same start", {
  plan <- mixture2p_plan()
  fitter <- recording_fitter()
  out <- benchmark_model(
    plan,
    design = small_design, runs = 2L, warmup_runs = 1L,
    .fitter = fitter$fit, .metrics = model_metrics()
  )
  log <- fitter$calls$log
  seeds <- vapply(log, `[[`, double(1), "seed")
  # two implementations per round, rounds 1 to 3, plan seed 7
  expect_identical(seeds, c(7, 7, 8, 8, 9, 9))
  same_start <- identical(log[[1L]]$init, log[[2L]]$init)
  expect_true(same_start)
  expect_false(identical(log[[1L]]$init, log[[3L]]$init))
  expect_length(log[[1L]]$init, 2L)
  record <- attr(out, "record")
  expect_identical(record$seeds, c(7, 8, 9))
  expect_identical(record$inits[[1L]], log[[1L]]$init)
  expect_identical(record$rows, 150L)
})

test_that("each implementation records its own thread count", {
  plan <- mixture2p_plan()
  fitter <- recording_fitter()
  # the stand-in metrics report no thread count, as cmdstanr's metadata does for
  # a brms program
  out <- benchmark_model(
    plan,
    design = small_design, runs = 1L, warmup_runs = 0L,
    .fitter = fitter$fit, .metrics = model_metrics()
  )
  expected <- c("current:1" = 1L, "current:2" = 2L)
  expect_identical(out$fit_threads, unname(expected[out$implementation]))
  threads <- vapply(fitter$calls$log, `[[`, integer(1), "threads")
  expect_setequal(threads, c(1L, 2L))
})

test_that("the speed-up is serial over threaded cost, paired by round", {
  plan <- mixture2p_plan()
  # model_metrics() times every chain at 1 second of sampling, so a chain's cost
  # is 1e6 / leapfrog us: 1000 us serial, and 625, 500 and 416.7 us threaded in
  # rounds 1 to 3 (seeds 7 to 9), per-round speed-ups 1.6, 2.0 and 2.4
  threaded <- c("7" = 1600, "8" = 2000, "9" = 2400)
  fitter <- recording_fitter(function(threads, seed) {
    if (threads == 1L) 1000 else threaded[[as.character(seed)]]
  })
  out <- benchmark_model(
    plan,
    design = small_design, runs = 3L, warmup_runs = 0L,
    .fitter = fitter$fit, .metrics = model_metrics()
  )
  summary <- attr(out, "record")$summary
  logs <- log(c(1.6, 2.0, 2.4))
  half <- stats::qt(0.975, df = 2) * stats::sd(logs) / sqrt(3)
  row <- summary[summary$implementation == "current:2", ]
  expect_equal(row$speedup, exp(mean(logs)))
  expect_equal(row$speedup_low, exp(mean(logs) - half))
  expect_equal(row$speedup_high, exp(mean(logs) + half))
  serial <- summary[summary$implementation == "current:1", ]
  expect_identical(serial$speedup, NA_real_)
})

test_that("a threaded run is noted only when one chunk holds all rows", {
  plan <- mixture2p_plan()
  # brms's default grainsize is max(100, ceiling(rows / (2 * threads))), so the
  # current code is one chunk at 100 rows or fewer; a reference brings its own
  # grainsize, which places the boundary elsewhere
  one_chunk <- function(rows, grainsize) {
    paste0(
      "the ", rows, " data rows fit in one chunk of the grainsize (",
      grainsize, "), so threading does not split the likelihood"
    )
  }
  first <- benchmark_model(
    plan,
    design = small_design, threads = 2L, runs = 1L, warmup_runs = 0L,
    .fitter = recording_fitter()$fit, .metrics = model_metrics()
  )
  published_at <- function(grainsize) {
    record <- attr(first, "record")
    record$implementations$grainsize <- grainsize
    record
  }
  cases <- list(
    two_at_100 = list(
      design = c(2L, 50L), threads = 2L, grainsize = 100L,
      note = one_chunk(100, 100)
    ),
    two_at_101 = list(
      design = c(1L, 101L), threads = 2L, grainsize = 100L, note = ""
    ),
    three_at_100 = list(
      design = c(2L, 50L), threads = 3L, grainsize = 100L,
      note = one_chunk(100, 100)
    ),
    four_at_101 = list(
      design = c(1L, 101L), threads = 4L, grainsize = 100L, note = ""
    ),
    two_at_2000 = list(
      design = c(20L, 100L), threads = 2L, grainsize = 500L, note = ""
    ),
    four_at_2000 = list(
      design = c(20L, 100L), threads = 4L, grainsize = 250L, note = ""
    ),
    reference_150_at_150 = list(
      design = c(3L, 50L), threads = 2L, reference = published_at(150L),
      checked = "reference:2", grainsize = 150L, note = one_chunk(150, 150)
    ),
    reference_149_at_150 = list(
      design = c(3L, 50L), threads = 2L, reference = published_at(149L),
      checked = "reference:2", grainsize = 149L, note = ""
    )
  )
  for (case in names(cases)) {
    expected <- cases[[case]]
    with_serial <- is.null(expected$reference)
    out <- benchmark_model(
      plan,
      design = list(
        n_subjects = expected$design[[1L]], n_trials = expected$design[[2L]]
      ),
      threads = if (with_serial) c(1L, expected$threads) else expected$threads,
      runs = 1L, warmup_runs = 0L, reference = expected$reference,
      .fitter = recording_fitter()$fit, .metrics = model_metrics()
    )
    impl <- attr(out, "record")$implementations
    checked <- expected$checked %||% paste0("current:", expected$threads)
    row <- impl[impl$implementation == checked, ]
    expect_identical(row$grainsize, expected$grainsize, info = case)
    expect_identical(row$note, expected$note, info = case)
    if (with_serial) {
      expect_identical(impl$note[impl$threads == 1L], "", info = case)
    }
  }
})

test_that("non-converged runs are counted, not warned; settings still warn", {
  plan <- mixture2p_plan()
  warnings <- character()
  out <- withCallingHandlers(
    benchmark_model(
      plan,
      design = small_design, runs = 2L, warmup_runs = 1L,
      .fitter = recording_fitter()$fit,
      .metrics = model_metrics(ess_bulk = c(200, 300), iter_by_threads = TRUE)
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("converge", warnings)))
  expect_true(any(grepl("same", warnings)))
  summary <- attr(out, "record")$summary
  expect_identical(summary$n_converged, c(0L, 0L))
  expect_identical(summary$n_not_converged, c(2L, 2L))
  gate <- benchmark_gate(out)
  expect_match(gate$note, "2 of 2 recorded runs did not converge")
  # summary() of the result warns as for any benchmark
  expect_warning(
    expect_warning(summary(out), "did not converge"),
    "same"
  )
})

test_that("a reference is fitted from its own program and starting values", {
  plan <- mixture2p_plan()
  first <- benchmark_model(
    plan,
    design = small_design, threads = 1L, runs = 2L, warmup_runs = 0L,
    .fitter = recording_fitter()$fit, .metrics = model_metrics()
  )
  published <- attr(first, "record")
  published$stan_code[["current:1"]] <- "// the published program"
  published$inits[[1L]] <- list(list(b = 1), list(b = 2))
  fitter <- recording_fitter()
  out <- benchmark_model(
    plan,
    design = small_design, threads = 1L, runs = 2L, warmup_runs = 0L,
    reference = published, .fitter = fitter$fit, .metrics = model_metrics()
  )
  log <- fitter$calls$log
  codes <- vapply(log, `[[`, character(1), "stan_code")
  reference_calls <- log[codes == "// the published program"]
  expect_length(reference_calls, 2L)
  expect_identical(reference_calls[[1L]]$init, list(list(b = 1), list(b = 2)))
  expect_identical(
    sort(unique(out$implementation)), c("current:1", "reference:1")
  )
  gate <- benchmark_gate(out)
  # the stand-in metrics give both the same cost
  expect_equal(gate$ratio, 1)
  expect_true(gate$pass)
})

test_that("a reference that does not fit the call is refused by name", {
  plan <- mixture2p_plan()
  first <- benchmark_model(
    plan,
    design = small_design, threads = 1L, runs = 1L, warmup_runs = 0L,
    .fitter = recording_fitter()$fit, .metrics = model_metrics()
  )
  published <- attr(first, "record")
  without <- function(field) {
    published[field] <- NULL
    published
  }
  no_column <- published
  no_column$implementations$n_parameters <- NULL
  future <- published
  future$format <- 99L
  other_model <- published
  other_model$model <- "ezdm"
  other_design <- published
  other_design$design$n_trials <- 60L
  null_model <- published
  null_model["model"] <- list(NULL)
  null_design <- published
  null_design["design"] <- list(NULL)
  # a record run at one and two threads whose two-thread program is lost
  both <- attr(benchmark_model(
    plan,
    design = small_design, threads = c(1L, 2L), runs = 1L, warmup_runs = 0L,
    .fitter = recording_fitter()$fit, .metrics = model_metrics()
  ), "record")
  no_code <- both
  no_code$stan_code[["current:2"]] <- NULL
  lacks <- "`reference` lacks the field"
  cases <- list(
    no_inits = list(record = without("inits"), message = paste(lacks, "inits")),
    no_model = list(record = without("model"), message = paste(lacks, "model")),
    null_model = list(record = null_model, message = paste(lacks, "model")),
    null_design = list(record = null_design, message = paste(lacks, "design")),
    no_column = list(
      record = no_column, message = "lacks the column n_parameters"
    ),
    format = list(record = future, message = "record format 99"),
    other_model = list(
      record = other_model, message = "record of \"ezdm\".*for \"mixture2p\""
    ),
    other_design = list(
      record = other_design, message = "3 subjects x 60 trials"
    ),
    threads = list(
      record = published, threads = c(1L, 2L),
      message = "no implementation \"current:2\""
    ),
    no_code = list(
      record = no_code, threads = c(1L, 2L),
      message = "no program for \"current:2\""
    ),
    rounds = list(
      record = published, runs = 2L,
      message = "initial values for 1 round, and this call runs 2"
    )
  )
  for (case in names(cases)) {
    expect_error(
      benchmark_model(
        plan,
        design = small_design, threads = cases[[case]]$threads %||% 1L,
        runs = cases[[case]]$runs %||% 1L, warmup_runs = 0L,
        reference = cases[[case]]$record, .fitter = recording_fitter()$fit,
        .metrics = model_metrics()
      ),
      cases[[case]]$message,
      info = case
    )
  }
})

test_that("a plan whose sampler thins is refused", {
  plan <- mixture2p_plan(sampler = list(thin = 2L))
  expect_error(
    benchmark_model(
      plan,
      design = small_design, .fitter = recording_fitter()$fit,
      .metrics = model_metrics()
    ),
    "thin"
  )
})

test_that("the default fitter needs cmdstanr, asked for before any data", {
  plan <- mixture2p_plan()
  local_mocked_bindings(
    check_installed = function(pkg, reason = NULL, ...) {
      if ("cmdstanr" %in% pkg) {
        cli::cli_abort("The package \"{pkg}\" is required {reason}")
      }
      invisible(TRUE)
    },
    .package = "rlang"
  )
  local_mocked_bindings(
    validation_data = function(...) stop("the data were simulated")
  )
  expect_error(
    benchmark_model(plan, design = small_design),
    "\"cmdstanr\" is required to fit the benchmark's Stan programs",
    fixed = TRUE
  )
  # a replaced fitter does not need it: the call goes on to the data
  expect_error(
    benchmark_model(
      plan,
      design = small_design, .fitter = recording_fitter()$fit,
      .metrics = model_metrics()
    ),
    "the data were simulated"
  )
})

test_that("a seed that is not whole is refused by its source before any fit", {
  plan <- mixture2p_plan()
  cases <- list(
    argument = list(
      plan = plan, seed = 1.5,
      message = "`seed` must hold whole numbers, not 1.5"
    ),
    plan = list(
      plan = validation_plan("mixture2p", seed = 2.5), seed = NULL,
      message = "`plan\\$seed` must hold whole numbers, not 2.5"
    )
  )
  for (case in names(cases)) {
    fitter <- recording_fitter()
    error <- expect_error(
      benchmark_model(
        cases[[case]]$plan,
        seed = cases[[case]]$seed, design = small_design, runs = 1L,
        warmup_runs = 0L, .fitter = fitter$fit, .metrics = model_metrics()
      ),
      cases[[case]]$message,
      info = case
    )
    expect_false(grepl("seeds", conditionMessage(error)), info = case)
    expect_length(fitter$calls$log, 0L)
  }
})

# publishing

test_that("a record is publishable only from a known machine at low load", {
  plan <- mixture2p_plan()
  info <- run_info()
  cases <- list(
    known = list(cpu = "A CPU", cores = 8L, load = 1, publishable = TRUE),
    no_cpu = list(
      cpu = NA_character_, cores = 8L, load = 1, publishable = FALSE
    ),
    no_cores = list(
      cpu = "A CPU", cores = NA_integer_, load = 1, publishable = FALSE
    ),
    busy = list(cpu = "A CPU", cores = 8L, load = 5, publishable = FALSE)
  )
  for (case in names(cases)) {
    machine <- info
    machine$cpu_model <- cases[[case]]$cpu
    machine$cores <- cases[[case]]$cores
    local_mocked_bindings(
      run_info = function() machine,
      machine_load = function(...) cases[[case]]$load
    )
    out <- benchmark_model(
      plan,
      design = small_design, threads = 1L, runs = 1L, warmup_runs = 0L,
      .fitter = recording_fitter()$fit, .metrics = model_metrics()
    )
    record <- attr(out, "record")
    expect_identical(
      record$machine$publishable, cases[[case]]$publishable,
      info = case
    )
    expect_identical(
      is.na(record$machine$unpublishable_reason), cases[[case]]$publishable,
      info = case
    )
    expect_false("hostname" %in% names(record$machine), info = case)
  }
})

test_that("the record keeps the load before the first run and after the last", {
  plan <- mixture2p_plan()
  machine <- run_info()
  machine$cpu_model <- "A CPU"
  machine$cores <- 8L
  # a reader that counts its calls: the n-th reading is n, so the order of
  # the readings is read off the values
  readings <- 0L
  local_mocked_bindings(
    run_info = function() machine,
    machine_load = function(...) {
      readings <<- readings + 1L
      as.double(readings)
    }
  )
  out <- benchmark_model(
    plan,
    design = small_design, threads = c(1L, 2L), runs = 1L, warmup_runs = 0L,
    .fitter = recording_fitter()$fit, .metrics = model_metrics()
  )
  record <- attr(out, "record")
  during <- c(out$load_start, out$load_end)
  expect_identical(record$machine$load_start, 1)
  expect_identical(record$machine$load_end, max(during) + 1)
  expect_identical(record$machine$load_end, as.double(readings))

  # an unreadable load at the end is `NA`; only the start decides
  # publishable, and a busy end does not change it
  cases <- list(
    end_unreadable = list(
      load = function(n) if (n == 1L) 1 else NA_real_,
      end = NA_real_, publishable = TRUE
    ),
    end_busy = list(
      load = function(n) if (n == 1L) 1 else 100,
      end = 100, publishable = TRUE
    ),
    both_unreadable = list(
      load = function(n) NA_real_, end = NA_real_, publishable = FALSE
    )
  )
  for (case in names(cases)) {
    readings <- 0L
    local_mocked_bindings(
      machine_load = function(...) {
        readings <<- readings + 1L
        cases[[case]]$load(readings)
      }
    )
    out <- benchmark_model(
      plan,
      design = small_design, threads = 1L, runs = 1L, warmup_runs = 0L,
      .fitter = recording_fitter()$fit, .metrics = model_metrics()
    )
    record <- attr(out, "record")
    expect_identical(record$machine$load_end, cases[[case]]$end, info = case)
    expect_identical(
      record$machine$publishable, cases[[case]]$publishable, info = case
    )
  }
})

test_that("an unpublishable record is written only when forced", {
  plan <- mixture2p_plan()
  machine <- run_info()
  machine$cpu_model <- NA_character_
  local_mocked_bindings(
    run_info = function() machine,
    machine_load = function(...) 1
  )
  out <- benchmark_model(
    plan,
    design = small_design, runs = 1L, warmup_runs = 0L,
    .fitter = recording_fitter()$fit, .metrics = model_metrics()
  )
  dir <- withr::local_tempdir()
  expect_error(write_benchmark_record(out, dir), "not publishable")
  expect_false(dir.exists(file.path(dir, "mixture2p")))

  paths <- write_benchmark_record(out, dir, force = TRUE)
  expect_identical(
    unname(paths),
    file.path(dir, "mixture2p", c("benchmark.rds", "benchmark-summary.csv"))
  )
  expect_identical(readRDS(paths[["rds"]]), attr(out, "record"))
  table <- utils::read.csv(paths[["csv"]])
  expect_identical(table$implementation, c("current:1", "current:2"))
  columns <- c("model", "n_subjects", "cpu_model", "cmdstan_version")
  expect_true(all(columns %in% names(table)))
})

test_that("the record's folder is the card's name, the model's by default", {
  result <- structure(
    list(
      plan = list(model_name = "sdm"),
      run_info = data.frame(
        when = "start", bmm_version = "1.4.2", bmm_ref = NA_character_
      )
    ),
    class = "bmmtools_validation"
  )
  record <- hand_benchmark_record(result)
  dir <- withr::local_tempdir()
  files <- c("benchmark.rds", "benchmark-summary.csv")

  paths <- write_benchmark_record(record, dir)
  expect_identical(unname(paths), file.path(dir, "sdm", files))
  paths <- write_benchmark_record(record, dir, card = "sdm_laplace")
  expect_identical(unname(paths), file.path(dir, "sdm_laplace", files))
  # the record is written as it is, the CSV keeps the model
  expect_identical(readRDS(paths[["rds"]]), record)
  expect_identical(utils::read.csv(paths[["csv"]])$model, c("sdm", "sdm"))
  # the CSV has the machine's end load beside its start load
  columns <- names(utils::read.csv(paths[["csv"]]))
  expect_identical(
    columns[match("load_start", columns) + 0:1], c("load_start", "load_end")
  )

  # `force` still works, by position and by name
  busy <- hand_benchmark_record(result, publishable = FALSE)
  expect_error(write_benchmark_record(busy, dir, card = "other"), "publishable")
  for (written in list(
    write_benchmark_record(busy, dir, TRUE, card = "by_position"),
    write_benchmark_record(busy, dir, force = TRUE, card = "by_name")
  )) {
    expect_true(file.exists(written[["rds"]]))
  }
  expect_identical(
    basename(dirname(unname(
      write_benchmark_record(busy, dir, TRUE)[["rds"]]
    ))),
    "sdm"
  )

  invalid <- list(
    upper_case = list("Sdm", '"Sdm"'),
    leading_digit = list("1sdm", '"1sdm"'),
    path_separator = list("a/b", '"a/b"'),
    not_a_string = list(1, "a number"),
    several = list(c("a", "b"), "a character vector")
  )
  fresh <- withr::local_tempdir()
  for (case in names(invalid)) {
    message <- tryCatch(
      write_benchmark_record(record, fresh, card = invalid[[case]][[1L]]),
      error = function(e) conditionMessage(e)
    )
    one_line <- sub(
      "\\. [i\u2139] ", ". ", gsub("\\s+", " ", cli::ansi_strip(message))
    )
    expect_identical(
      one_line,
      paste0(
        "`card` must be lower-case letters, digits and underscores, ",
        "starting with a letter, not ", invalid[[case]][[2L]], ". ",
        "Without `card`, the model's name is used."
      ),
      info = case
    )
  }
  expect_length(list.files(fresh), 0L)
})

test_that("a benchmark is refused where it is not of the card's run", {
  # a result as the card and the card summary read it, without a run
  result <- structure(
    list(
      plan = list(model_name = "mixture2p"),
      run_info = data.frame(
        when = "start", bmm_version = "1.4.2", bmm_ref = NA_character_
      )
    ),
    class = "bmmtools_validation"
  )
  record <- hand_benchmark_record(result)
  without <- function(part, field) {
    if (is.null(field)) {
      record[[part]] <- NULL
    } else {
      record[[part]][[field]] <- NULL
    }
    record
  }
  plain <- structure(
    tibble::tibble(implementation = "a"),
    class = c("bmmtools_benchmark", "tbl_df", "tbl", "data.frame")
  )
  cases <- list(
    number = list(
      benchmark = 1, message = "result or its record, not a number"
    ),
    empty_list = list(
      benchmark = list(), message = "result or its record, not an empty list"
    ),
    other_list = list(
      benchmark = list(a = 1), message = "result or its record, not a list"
    ),
    plain_benchmark = list(
      benchmark = plain, message = "result or its record, not a"
    ),
    other_model = list(
      benchmark = utils::modifyList(record, list(model = "ezdm")),
      message = "record of \"ezdm\", and the result is of \"mixture2p\""
    ),
    other_version = list(
      benchmark = hand_benchmark_record(result, bmm_version = "1.5.0"),
      message = "run with bmm 1.5.0, and the result with bmm 1.4.2"
    ),
    other_commit = list(
      benchmark = hand_benchmark_record(result, bmm_ref = "0123abc"),
      message = "run with bmm 1.4.2 at 0123abc, and the result with bmm 1.4.2"
    ),
    no_summary = list(
      benchmark = without("summary", NULL), message = "lacks the field summary"
    ),
    no_speedup = list(
      benchmark = without("summary", "speedup"),
      message = "lacks the field summary$speedup"
    ),
    no_cpu = list(
      benchmark = without("machine", "cpu_model"),
      message = "lacks the field machine$cpu_model"
    ),
    no_load_end = list(
      benchmark = without("machine", "load_end"),
      message = "lacks the field machine$load_end"
    ),
    no_trials = list(
      benchmark = without("design", "n_trials"),
      message = "lacks the field design$n_trials"
    ),
    no_cpu_no_speedup = list(
      benchmark = local({
        record$machine$cpu_model <- NULL
        record$summary$speedup <- NULL
        record
      }),
      message = "lacks the fields machine$cpu_model and summary$speedup"
    ),
    only_a_model = list(
      benchmark = list(model = "mixture2p"),
      message = "lacks the fields design, rows, machine, and summary"
    )
  )
  path <- file.path(withr::local_tempdir(), "s.json")
  # the message on one line, as a reader sees it
  refusal <- function(expr) {
    tryCatch(
      {
        expr
        ""
      },
      error = function(e) {
        gsub("\\s+", " ", cli::ansi_strip(conditionMessage(e)))
      }
    )
  }
  for (case in names(cases)) {
    benchmark <- cases[[case]]$benchmark
    expected <- cases[[case]]$message
    for (call in c("render_card", "write_card_summary")) {
      message <- refusal(if (call == "render_card") {
        render_card(result, tempfile(), benchmark = benchmark)
      } else {
        write_card_summary(result, path, benchmark = benchmark)
      })
      expect_match(message, "`benchmark`", fixed = TRUE, info = case)
      expect_match(message, expected, fixed = TRUE, info = paste(call, case))
      # a record that lacks fields is told what is accepted
      if (grepl("lacks", expected, fixed = TRUE)) {
        expect_match(
          message, "It must be a `benchmark_model()` result or its record",
          fixed = TRUE, info = paste(call, case)
        )
      }
    }
    # the record alone, without a result: only what is not a record or
    # lacks a field is refused
    if (!case %in% c("other_model", "other_version", "other_commit")) {
      message <- refusal(
        write_benchmark_record(benchmark, withr::local_tempdir())
      )
      expect_match(message, "`x`", fixed = TRUE, info = case)
      expect_match(message, expected, fixed = TRUE, info = case)
    }
  }
  expect_false(file.exists(path))
})
