# Hand-built parts for the benchmark module, so that every rule is
# tested without a fit and without Stan.

# chains x {warmup, sample} elapsed times, shaped like
# `rstan::get_elapsed_time()`
fake_elapsed <- function(warmup, sample) {
  n <- max(length(warmup), length(sample))
  out <- cbind(
    warmup = as.double(rep_len(warmup, n)),
    sample = as.double(rep_len(sample, n))
  )
  rownames(out) <- paste0("chain:", seq_len(n))
  out
}

# per-chain leapfrog counts, the shape benchmark reduces `nuts_params()` to
fake_leapfrog <- function(leapfrog, draws = 500L) {
  tibble::tibble(
    chain = seq_along(leapfrog),
    leapfrog = as.double(leapfrog),
    draws = as.integer(rep_len(draws, length(leapfrog)))
  )
}

# a `summarise_draws()`-shaped table; `NA` rhat marks a constant
fake_bench_diagnostics <- function(rhat = c(1.00, 1.01),
                                   ess_bulk = c(800, 600),
                                   ess_tail = c(700, 500),
                                   variable = NULL) {
  variable <- variable %||% paste0("b_p", seq_along(rhat))
  tibble::tibble(
    variable = variable, rhat = as.double(rhat),
    ess_bulk = as.double(ess_bulk), ess_tail = as.double(ess_tail)
  )
}

fake_bench_settings <- function(...) {
  utils::modifyList(
    list(
      backend = "cmdstanr", chains = 2L, iter = 1000L, warmup = 500L,
      thin = 1L, fit_cores = 2L, fit_threads = NA_integer_, seed = 1
    ),
    list(...)
  )
}

# a fitter that sleeps a known time and returns a marked object; with
# `mock_metrics()` it tests the orchestration without compiling a model
sleeping_fitter <- function(seconds = 0, leapfrog = 1000, label = "mock",
                            error_on = integer()) {
  calls <- 0L
  function(data, ...) {
    calls <<- calls + 1L
    if (calls %in% error_on) {
      stop("mock failure on call ", calls, call. = FALSE)
    }
    if (seconds > 0) Sys.sleep(seconds)
    structure(
      list(
        label = label, call_index = calls, rows = nrow(data),
        leapfrog = leapfrog
      ),
      class = "mock_bench_fit"
    )
  }
}

# `.metrics` stand-in for a `mock_bench_fit`, returning a real benchmark row
mock_metrics <- function(scale = 1) {
  function(fit, wall_seconds = NA_real_, compile_seconds = NA_real_,
           compile_source = NA_character_, ...) {
    benchmark_from_parts(
      elapsed = fake_elapsed(warmup = c(1, 1) * scale, sample = c(1, 1) * scale),
      leapfrog = fake_leapfrog(rep(fit$leapfrog, 2L)),
      diagnostics = fake_bench_diagnostics(),
      nuts = NULL,
      wall_seconds = wall_seconds,
      compile_seconds = compile_seconds,
      compile_source = compile_source,
      settings = fake_bench_settings()
    )
  }
}
