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

# A stand-in for cmdstanr's `CmdStanMCMC`, exposing what cmdstanr 0.9.0
# documents: `$time()` (a list whose `chains` data frame has `chain_id`,
# `warmup`, `sampling`, `total`), `$draws()` and
# `$sampler_diagnostics(inc_warmup)` (iterations x chains x variables draws
# arrays; asking for warmup a fit did not save is an error), and `$metadata()`
# (`iter_warmup`, `iter_sampling`, `thin`, `save_warmup`, `max_treedepth`,
# `seed`, `threads_per_chain` when threaded). `save_warmup = NULL` leaves the
# setting out of the metadata.
fake_cmdstan_fit <- function(warmup_seconds = c(3, 4),
                             sample_seconds = c(1, 2),
                             leapfrog = 10,
                             warmup_leapfrog = 20,
                             divergent = 0,
                             n_warmup = 100L,
                             n_sampling = 100L,
                             thin = 1L,
                             save_warmup = TRUE,
                             threads_per_chain = NULL,
                             seed = 3) {
  chains <- length(sample_seconds)
  diagnostics <- function(n, leapfrog, divergent) {
    values <- c(
      treedepth__ = 3, divergent__ = 0, n_leapfrog__ = leapfrog,
      stepsize__ = 0.5, accept_stat__ = 0.9, energy__ = 1
    )
    out <- array(
      rep(values, each = n * chains),
      dim = c(n, chains, length(values)),
      dimnames = list(NULL, NULL, names(values))
    )
    # one divergent transition in the first `divergent` iterations of every
    # chain
    if (divergent > 0) out[seq_len(divergent), , "divergent__"] <- 1
    posterior::as_draws_array(out)
  }
  draws <- withr::with_seed(1, array(
    c(stats::rnorm(n_sampling * chains), stats::rnorm(n_sampling * chains)),
    dim = c(n_sampling, chains, 2L),
    dimnames = list(NULL, NULL, c("lp__", "b"))
  ))
  # typed as cmdstanr's CSV reader stores them: numbers as doubles, and a
  # true/false setting as 1L/0L
  metadata <- list(
    iter_warmup = as.double(n_warmup), iter_sampling = as.double(n_sampling),
    thin = as.double(thin), max_treedepth = 10, seed = as.double(seed)
  )
  if (!is.null(save_warmup)) metadata$save_warmup <- as.integer(save_warmup)
  if (!is.null(threads_per_chain)) {
    metadata$threads_per_chain <- as.double(threads_per_chain)
  }
  structure(
    list(
      time = function() {
        list(
          total = sum(warmup_seconds + sample_seconds),
          chains = data.frame(
            chain_id = seq_len(chains), warmup = warmup_seconds,
            sampling = sample_seconds,
            total = warmup_seconds + sample_seconds
          )
        )
      },
      draws = function(...) posterior::as_draws_array(draws),
      sampler_diagnostics = function(inc_warmup = FALSE) {
        sampling <- diagnostics(n_sampling, leapfrog, divergent)
        if (!inc_warmup) {
          return(sampling)
        }
        if (!isTRUE(save_warmup)) {
          stop(
            "Warmup sampler diagnostics were requested from a fit object ",
            "without them!"
          )
        }
        posterior::bind_draws(
          diagnostics(n_warmup, warmup_leapfrog, 0), sampling,
          along = "iteration"
        )
      },
      metadata = function() metadata
    ),
    class = c("CmdStanMCMC", "CmdStanFit", "R6")
  )
}

# `.fitter` stand-in for benchmark_model(): records each call in `calls` and
# returns a `mock_bench_fit` marked with its thread count, whose leapfrog steps
# per chain `leapfrog(threads, seed)` gives
recording_fitter <- function(leapfrog = function(threads, seed) 1000) {
  calls <- new.env()
  calls$log <- list()
  fit <- function(stan_code, data, init, seed, chains, iter, warmup, threads) {
    calls$log[[length(calls$log) + 1L]] <- list(
      stan_code = stan_code, data = data, init = init, seed = seed,
      threads = threads
    )
    structure(
      list(leapfrog = leapfrog(threads, seed), threads = threads),
      class = "mock_bench_fit"
    )
  }
  list(fit = fit, calls = calls)
}

# `.metrics` stand-in for benchmark_model(): `ess_bulk` decides convergence
# against the bar of 400, and `iter_by_threads` reports a different `iter` per
# thread count
model_metrics <- function(ess_bulk = c(800, 600), iter_by_threads = FALSE) {
  function(fit, wall_seconds = NA_real_, compile_seconds = NA_real_,
           compile_source = NA_character_, ...) {
    settings <- fake_bench_settings()
    if (iter_by_threads) settings$iter <- 1000L + fit$threads
    benchmark_from_parts(
      elapsed = fake_elapsed(warmup = c(1, 1), sample = c(1, 1)),
      leapfrog = fake_leapfrog(rep(fit$leapfrog, 2L)),
      diagnostics = fake_bench_diagnostics(ess_bulk = ess_bulk),
      wall_seconds = wall_seconds,
      settings = settings
    )
  }
}

# A published benchmark record built by hand, of the model and bmm build of
# `result`, with the fields the card and the card summary read. One and two
# threads; the two-thread cost is half the serial one, so the speed-up is 2 by
# its definition (serial cost over threaded cost). `...` replaces fields of the
# machine row.
hand_benchmark_record <- function(result, ...) {
  start <- as.data.frame(result$run_info)[1L, , drop = FALSE]
  ref <- if ("bmm_ref" %in% names(start)) start$bmm_ref else NA_character_
  machine <- tibble::tibble(
    cores = 8L, cpu_model = "Test CPU", bmm_version = start$bmm_version,
    bmm_ref = ref, cmdstan_version = "2.40.0",
    timestamp = as.POSIXct("2026-01-01 12:00:00", tz = "UTC"),
    load_start = 1.5, load_end = 2.5, publishable = TRUE,
    unpublishable_reason = NA_character_
  )
  changed <- list(...)
  for (field in names(changed)) machine[[field]] <- changed[[field]]
  list(
    format = 1L,
    model = result$plan$model_name,
    design = list(n_subjects = 20L, n_trials = 100L),
    rows = 2000L,
    machine = machine,
    summary = tibble::tibble(
      implementation = c("current:1", "current:2"),
      role = "current",
      threads = c(1L, 2L),
      n_runs = c(5L, 4L),
      n_converged = c(3L, 4L),
      n_not_converged = c(2L, 0L),
      n_error = 0L,
      us_per_gradient_median = c(1234, 617),
      us_per_gradient_mad = c(12.5, 8.25),
      us_per_gradient_warmup_median = c(1850, 951),
      ess_bulk_per_chain_sec_sampling_median = c(87.6, 165),
      ess_tail_per_chain_sec_sampling_median = c(70.1, 133),
      speedup = c(NA, 2),
      speedup_low = c(NA, 1.9),
      speedup_high = c(NA, 2.1)
    )
  )
}
