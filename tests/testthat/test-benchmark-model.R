# benchmark_model() builds the model's real Stan program and data through bmm,
# and fits nothing: a recording `.fitter` and a stand-in `.metrics` take the
# place of cmdstanr.

small_design <- list(n_subjects = 3L, n_trials = 50L)

mixture2p_plan <- function(...) {
  skip_if_no_bmm_model("mixture2p")
  skip_if_not_installed("brms")
  validation_plan("mixture2p", seed = 7, ...)
}

# rows for benchmark_gate(): one current and one reference run per pair, with
# the reference's cost 100 and the current cost 100 times the given ratio
gate_input <- function(ratios, reference = TRUE, converged = TRUE) {
  pairs <- seq_along(ratios)
  rows <- tibble::tibble(
    implementation = "current:1", pair = pairs, warmup_run = FALSE,
    us_per_gradient = 100 * ratios, converged = converged, error = ""
  )
  implementations <- tibble::tibble(
    implementation = "current:1", role = "current", threads = 1L,
    grainsize = NA_integer_, code_hash = "a", n_parameters = 4L, note = ""
  )
  if (reference) {
    rows <- dplyr::bind_rows(rows, tibble::tibble(
      implementation = "reference:1", pair = pairs, warmup_run = FALSE,
      us_per_gradient = 100, converged = TRUE, error = ""
    ))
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

test_that("one pair gives a ratio without a spread", {
  gate <- benchmark_gate(gate_input(1.1))
  expect_equal(gate$ratio, 1.1)
  expect_identical(gate$sigma_log, NA_real_)
  expect_identical(gate$p_pass_unchanged, NA_real_)
  expect_identical(gate$ci_method, "single pair")
  expect_true(gate$pass)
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
  expect_error(benchmark_gate(gate_input(1.1), metric = "nope"), "metric")
  expect_error(benchmark_gate(gate_input(1.1), ci_level = 1), "ci_level")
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

test_that("the speed-up is the serial cost over the threaded, paired by round", {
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
  expect_identical(summary$speedup[summary$implementation == "current:1"], NA_real_)
})

test_that("a threaded implementation notes data too small to split", {
  plan <- mixture2p_plan()
  # brms's default grainsize is max(100, rows / (2 * threads)); with two
  # threads, 150 rows give 100, below one chunk per thread, and 2000 rows give
  # 500, above it
  cases <- list(
    small = list(
      design = list(n_subjects = 3L, n_trials = 50L),
      grainsize = 100L, noted = TRUE
    ),
    large = list(
      design = list(n_subjects = 20L, n_trials = 100L),
      grainsize = 500L, noted = FALSE
    )
  )
  for (case in names(cases)) {
    out <- benchmark_model(
      plan,
      design = cases[[case]]$design, runs = 1L, warmup_runs = 0L,
      .fitter = recording_fitter()$fit, .metrics = model_metrics()
    )
    impl <- attr(out, "record")$implementations
    threaded <- impl[impl$threads == 2L, ]
    expect_identical(threaded$grainsize, cases[[case]]$grainsize, info = case)
    expect_identical(nzchar(threaded$note), cases[[case]]$noted, info = case)
    expect_identical(impl$note[impl$threads == 1L], "", info = case)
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

test_that("a reference missing a field is refused with its name", {
  plan <- mixture2p_plan()
  first <- benchmark_model(
    plan,
    design = small_design, threads = 1L, runs = 1L, warmup_runs = 0L,
    .fitter = recording_fitter()$fit, .metrics = model_metrics()
  )
  published <- attr(first, "record")
  published$inits <- NULL
  expect_error(
    benchmark_model(
      plan,
      design = small_design, threads = 1L, runs = 1L, warmup_runs = 0L,
      reference = published, .fitter = recording_fitter()$fit,
      .metrics = model_metrics()
    ),
    "inits"
  )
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
