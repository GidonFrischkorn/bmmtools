#' Benchmark one model on a fixed design
#'
#' `r lifecycle::badge("experimental")`
#'
#' Fits the model a [validation_plan()] validates, on one data set of a
#' fixed design, in rotated rounds per thread count, and returns every run
#' with a record that can be published beside the model's card and used as
#' the reference of a later call. The current code and, with a
#' `reference`, the published code are fitted by the same route (the Stan
#' program, its data and its initial values through cmdstanr), so that a
#' ratio between them compares programs. [benchmark_gate()] judges that
#' ratio.
#'
#' @param plan A [validation_plan()]. The model, the formula and the
#'   generating values come from it, so the benchmark measures the model
#'   the card validates.
#' @param design `list(n_subjects =, n_trials =)`, the design of the one
#'   data set every round fits. `NULL` takes the `benchmark$design` of the
#'   model's [validation_defaults()] entry, 20 subjects by 100 trials.
#' @param threads Thread counts per chain. Each is an implementation of its
#'   own: `1` fits without threading, `k > 1` with
#'   `brms::threading(k, static = TRUE)`, the mode whose results repeat at
#'   a seed.
#' @param runs Recorded rounds.
#' @param warmup_runs Leading rounds that are run, returned and left out
#'   of the record's summary and of [benchmark_gate()]; the first one also
#'   compiles each program.
#' @param seed One whole number; `NULL` takes the plan's seed. The data
#'   set is simulated once under it. Round r fits every implementation
#'   with the sampler seed `seed + r - 1` and initial values drawn under
#'   that seed by bmm's own initial-value function.
#' @param reference `NULL`, or the `record` of an earlier call (as
#'   [write_benchmark_record()] stores it). Each thread count then gains an
#'   implementation `"reference:<k>"` that fits the record's Stan program on
#'   the record's data from the record's initial values, rotated with the
#'   current code. The record must be of the same model and design, and hold
#'   initial values for at least as many rounds.
#' @param chains,iter,warmup The sampler, the same for every
#'   implementation: `iter` counts warmup and sampling iterations together.
#'   Warmup draws are saved, so that the warmup-phase cost per gradient is
#'   known, and draws are never thinned: a plan whose sampler thins is
#'   refused.
#' @param on_error As in [benchmark()].
#' @param .fitter The function that fits one program, for tests: it is
#'   called with `stan_code`, `data`, `init` (one list per chain), `seed`,
#'   `chains`, `iter`, `warmup` and `threads`. By default the program is
#'   compiled once with cmdstanr and sampled, which needs the cmdstanr
#'   package and CmdStan; the program is built with bmm and brms alone, as
#'   the cmdstanr backend would get it.
#' @param .metrics As in [benchmark()]; [benchmark_metrics()] by default.
#'
#' @return A [benchmark()] result, one row per run, with the implementations
#'   `"current:<k>"` and `"reference:<k>"` and `fit_threads` set to each
#'   implementation's thread count. The attribute `record` is a list:
#'
#'   * `model`, `plan_hash`, `design`, `rows` (data rows), `seed`, `seeds`
#'     (one per round) and `sampler`;
#'   * `implementations`: one row per implementation with `implementation`,
#'     `role`, `threads`, `grainsize` (`NA` without threading),
#'     `code_hash`, `n_parameters` (scalar parameters the program declares)
#'     and `note`;
#'   * `stan_code` (per implementation), `standata` (the data without
#'     threading) and `inits` (per round, one list per chain), so that a
#'     later call can fit the same program on the same data from the same
#'     start without the bmm build that made it;
#'   * `machine`: the [run_info()] row at the start without the host
#'     name, `load_start` and `load_end` (the 1-minute load before the
#'     first run and after the last, `NA` where it cannot be read),
#'     `publishable` and `unpublishable_reason`;
#'   * `summary`: one row per implementation with the recorded runs
#'     (`n_runs`, `n_converged`, `n_not_converged`, `n_error`), the median
#'     and MAD of `us_per_gradient`, `us_per_gradient_warmup`,
#'     `ess_bulk_per_chain_sec_sampling` and
#'     `ess_tail_per_chain_sec_sampling`, and `speedup` with `speedup_low`
#'     and `speedup_high`, the paired ratio of the one-thread cost per
#'     gradient over this implementation's;
#'   * `format` and `bmmtools_version`.
#'
#' @details
#' A record is publishable when the machine names its CPU and its cores
#' and its 1-minute load at the start is at most half its cores. The load
#' at the end includes the benchmark's own chains and is reported, not
#' judged. Inside a sandbox that hides the machine, the record is not
#' publishable; the ratios of [benchmark_gate()] are taken within one call
#' and are still judged.
#'
#' Short runs often fall below the convergence bar on effective sample
#' size. They are kept and counted, per implementation, in the record's
#' summary, and [benchmark_gate()] names the count in its `note`; no
#' warning is raised for them. Calling `summary()` on the result warns as
#' it does for any [benchmark()].
#'
#' A threaded implementation is noted when the data have no more rows than
#' brms's grainsize: the likelihood is then one chunk, so threading does not
#' split it. This is common for a model fitted to one aggregated row per
#' subject.
#'
#' @examples
#' \dontrun{
#' plan <- validation_plan("mixture2p", seed = 1)
#' published <- benchmark_model(plan)
#' write_benchmark_record(published, "cards")
#' later <- benchmark_model(
#'   plan,
#'   reference = readRDS("cards/mixture2p/benchmark.rds")
#' )
#' benchmark_gate(later)
#' }
#'
#' @seealso [benchmark_gate()], [write_benchmark_record()], [benchmark()]
#' @export
benchmark_model <- function(plan,
                            design = NULL,
                            threads = c(1L, 2L),
                            runs = 5L,
                            warmup_runs = 1L,
                            seed = NULL,
                            reference = NULL,
                            chains = 2L,
                            iter = 1000L,
                            warmup = 500L,
                            on_error = c("record", "stop"),
                            .fitter = NULL,
                            .metrics = NULL) {
  check_validation_plan(plan)
  on_error <- rlang::arg_match(on_error)
  bad_threads <- !is.numeric(threads) || length(threads) == 0L ||
    anyNA(threads) || any(threads < 1) || any(threads != round(threads)) ||
    anyDuplicated(threads) > 0L
  if (bad_threads) {
    cli::cli_abort(
      "{.arg threads} must be distinct whole numbers of at least 1, \\
       not {.obj_type_friendly {threads}}."
    )
  }
  threads <- as.integer(threads)
  runs <- check_count(runs, "runs", 1L)
  warmup_runs <- check_count(warmup_runs, "warmup_runs", 0L)
  chains <- check_count(chains, "chains", 1L)
  iter <- check_count(iter, "iter", 2L)
  warmup <- check_count(warmup, "warmup", 1L)
  if (warmup >= iter) {
    cli::cli_abort(
      "{.arg warmup} must be below {.arg iter}, which counts warmup and \\
       sampling iterations together; {.arg warmup} is {warmup} and \\
       {.arg iter} is {iter}."
    )
  }
  thin <- plan$sampler$thin
  if (!is.null(thin) && !identical(as.numeric(thin), 1)) {
    cli::cli_abort(c(
      "The plan's sampler sets {.field thin} to {thin}; a benchmark fits \\
       unthinned draws.",
      i = "The cost per gradient divides the sampling time by the leapfrog \\
           steps of the saved draws, so thinning would inflate it."
    ))
  }
  seed_arg <- if (is.null(seed)) "plan$seed" else "seed"
  seed <- check_plan_seed(seed %||% plan$seed)
  check_whole_seed(seed, seed_arg)
  rounds <- warmup_runs + runs
  seeds <- seed + seq_len(rounds) - 1
  fit_rng_seed(seeds)
  entry <- validation_defaults(plan$model_name) %||%
    generic_validation_defaults()
  design <- check_benchmark_design(design %||% entry$benchmark$design)
  if (!is.null(reference)) {
    check_benchmark_record(
      reference, plan$model_name, design, threads, rounds
    )
  }
  fitter <- .fitter %||% fit_stan_program
  if (!is.function(fitter)) {
    cli::cli_abort(
      "{.arg .fitter} must be a function, not {.obj_type_friendly {fitter}}."
    )
  }
  rlang::check_installed("bmm", "to build the model's Stan program.")
  rlang::check_installed("brms", "to build the model's Stan program.")
  if (is.null(.fitter)) {
    rlang::check_installed("cmdstanr", "to fit the benchmark's Stan programs.")
  }

  # published with the card, so the machine is described but not named
  machine <- run_info()
  machine$hostname <- NULL
  load_start <- machine_load()
  data <- validation_data(plan, design$n_subjects, design$n_trials, seed)
  formula <- validation_formula(plan)
  # the program bmm would sample under cmdstanr, generated without cmdstanr:
  # brms writes the code for a backend without loading it
  programs <- lapply(threads, function(k) {
    threading <- if (k > 1L) brms::threading(k, static = TRUE)
    standata <- bmm::standata(formula, data, plan$model, threads = threading)
    list(
      stan_code = as.character(bmm::stancode(
        formula, data, plan$model,
        backend = "cmdstanr", threads = threading
      )),
      standata = standata,
      grainsize = if (k > 1L) as.integer(standata$grainsize) else NA_integer_
    )
  })
  standata <- programs[[1L]]$standata
  standata$grainsize <- NULL
  # bmm's initial-value function needs a configured fit object. An empty fit
  # compiles nothing, and rstan is brms's own import, so it is always there.
  # The parameters do not depend on threading or the backend, so one serial
  # fit draws the starting values every implementation of a round starts from
  empty <- bmm::bmm(
    formula, data, plan$model,
    backend = "rstan", empty = TRUE
  )
  initfun <- bmm::create_initfun(
    empty$bmm$model, empty$data, empty$formula, empty$prior
  )
  inits <- lapply(seeds, function(s) {
    withr::with_seed(s, lapply(seq_len(chains), function(i) initfun()))
  })
  n_parameters <- length(unlist(inits[[1L]][[1L]]))
  rows <- nrow(data)

  current <- tibble::tibble(
    implementation = paste0("current:", threads),
    role = "current",
    threads = threads,
    grainsize = vapply(programs, `[[`, integer(1), "grainsize"),
    code_hash = vapply(
      programs, function(p) rlang::hash(p$stan_code), character(1)
    ),
    n_parameters = n_parameters
  )
  stan_code <- stats::setNames(
    lapply(programs, `[[`, "stan_code"), current$implementation
  )
  implementations <- current
  if (!is.null(reference)) {
    from <- match(
      paste0("current:", threads),
      reference$implementations$implementation
    )
    published <- reference$implementations[from, , drop = FALSE]
    implementations <- dplyr::bind_rows(current, tibble::tibble(
      implementation = paste0("reference:", threads),
      role = "reference",
      threads = threads,
      grainsize = as.integer(published$grainsize),
      code_hash = published$code_hash,
      n_parameters = as.integer(published$n_parameters)
    ))
    stan_code <- c(stan_code, stats::setNames(
      reference$stan_code[published$implementation],
      paste0("reference:", threads)
    ))
  }
  one_chunk <- implementations$threads > 1L &
    rows <= implementations$grainsize
  implementations$note <- ifelse(
    is_true_vec(one_chunk),
    paste0(
      "the ", rows, " data rows fit in one chunk of the grainsize (",
      implementations$grainsize, "), so threading does not split the ",
      "likelihood"
    ),
    ""
  )

  fits <- lapply(seq_len(nrow(implementations)), function(i) {
    is_reference <- implementations$role[[i]] == "reference"
    k <- implementations$threads[[i]]
    program_data <- if (is_reference) reference$standata else standata
    if (k > 1L) program_data$grainsize <- implementations$grainsize[[i]]
    starts <- if (is_reference) reference$inits else inits
    code <- stan_code[[implementations$implementation[[i]]]]
    function(data, seed, chains, iter, warmup, ...) {
      fitter(
        stan_code = code, data = program_data,
        init = starts[[match(seed, seeds)]], seed = seed, chains = chains,
        iter = iter, warmup = warmup, threads = k
      )
    }
  })
  names(fits) <- implementations$implementation
  out <- benchmark(
    fits, data,
    chains = chains, iter = iter, warmup = warmup, thin = 1L,
    cores = chains, backend = "cmdstanr",
    runs = runs, warmup_runs = warmup_runs, compile = FALSE,
    on_error = on_error, order = "rotate", seeds = seeds, .metrics = .metrics
  )
  load_end <- machine_load()
  # the thread count each implementation was asked for, whatever `.metrics`
  # reads off the fit
  out$fit_threads <- implementations$threads[
    match(out$implementation, implementations$implementation)
  ]

  recorded <- tibble::as_tibble(out)
  recorded <- recorded[!is_true_vec(recorded$warmup_run), , drop = FALSE]
  # the settings warning stands; the convergence warning would fire on
  # nearly every short run, so the counts go to the record instead
  warn_benchmark_settings(recorded)
  summarised <- c(
    "us_per_gradient", "us_per_gradient_warmup",
    "ess_bulk_per_chain_sec_sampling", "ess_tail_per_chain_sec_sampling"
  )
  per_metric <- benchmark_per_implementation(recorded, summarised)
  summary <- dplyr::bind_rows(lapply(
    seq_len(nrow(implementations)),
    function(i) {
      name <- implementations$implementation[[i]]
      these <- recorded[recorded$implementation == name, , drop = FALSE]
      mine <- per_metric[per_metric$implementation == name, , drop = FALSE]
      row <- tibble::tibble(
        implementation = name,
        role = implementations$role[[i]],
        threads = implementations$threads[[i]],
        n_runs = mine$n_runs[[1L]],
        n_converged = sum(is_true_vec(these$converged)),
        n_not_converged = mine$n_not_converged[[1L]],
        n_error = mine$n_error[[1L]]
      )
      for (metric in summarised) {
        at <- match(metric, mine$metric)
        row[[paste0(metric, "_median")]] <- mine$median[at]
        row[[paste0(metric, "_mad")]] <- mine$mad[at]
      }
      serial <- paste0(implementations$role[[i]], ":1")
      has_serial <- implementations$threads[[i]] > 1L &&
        serial %in% implementations$implementation
      speedup <- if (has_serial) {
        paired_ratio(
          recorded[recorded$implementation == serial, , drop = FALSE],
          these, "us_per_gradient", 0.95
        )
      } else {
        list(ratio = NA_real_, ci_low = NA_real_, ci_high = NA_real_)
      }
      row$speedup <- speedup$ratio
      row$speedup_low <- speedup$ci_low
      row$speedup_high <- speedup$ci_high
      row
    }
  ))

  busy <- is_true_vec(load_start > machine$cores / 2)
  reasons <- c(
    if (is.na(machine$cpu_model)) "the CPU model is unknown",
    if (is.na(machine$cores)) "the number of cores is unknown",
    if (is.na(load_start)) "the load at the start is unknown",
    if (busy) {
      paste0(
        "the load at the start (", load_start, ") exceeds half the ",
        machine$cores, " cores"
      )
    }
  )
  machine$load_start <- load_start
  machine$load_end <- load_end
  machine$publishable <- length(reasons) == 0L
  machine$unpublishable_reason <- if (length(reasons) == 0L) {
    NA_character_
  } else {
    paste(reasons, collapse = "; ")
  }

  attr(out, "record") <- list(
    format = 1L,
    bmmtools_version = package_version_string("bmmtools"),
    model = plan$model_name,
    plan_hash = plan$hash,
    design = design,
    rows = rows,
    seed = as.double(seed),
    seeds = seeds,
    sampler = list(
      backend = "cmdstanr", chains = chains, iter = iter, warmup = warmup,
      thin = 1L, cores = chains, save_warmup = TRUE, threading = "static"
    ),
    implementations = implementations,
    stan_code = stan_code,
    standata = standata,
    inits = inits,
    machine = machine,
    summary = summary
  )
  out
}

# a design names its subjects and its trials per subject, both whole numbers
check_benchmark_design <- function(design, call = rlang::caller_env()) {
  ok <- is.list(design) && all(c("n_subjects", "n_trials") %in% names(design))
  if (!ok) {
    cli::cli_abort(
      "{.arg design} must be a list with {.field n_subjects} and \\
       {.field n_trials}, not {.obj_type_friendly {design}}.",
      call = call
    )
  }
  list(
    n_subjects = check_count(design$n_subjects, "design$n_subjects", 1L, call),
    n_trials = check_count(design$n_trials, "design$n_trials", 1L, call)
  )
}

# a record read back from disk may come from another bmmtools or model: every
# field the reference implementations and the gate read is named when it is
# missing, never filled with a default
check_benchmark_record <- function(record, model, design, threads, rounds,
                                   call = rlang::caller_env()) {
  if (!is.list(record) || is.data.frame(record)) {
    cli::cli_abort(
      "{.arg reference} must be a benchmark record, \\
       not {.obj_type_friendly {record}}.",
      call = call
    )
  }
  needed <- c(
    "format", "model", "design", "implementations", "stan_code", "standata",
    "inits"
  )
  missing <- needed[vapply(
    needed, function(field) is.null(record[[field]]), logical(1)
  )]
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg reference} lacks the field{?s} {.field {missing}}.",
      call = call
    )
  }
  if (!identical(as.integer(record$format), 1L)) {
    cli::cli_abort(
      c(
        "{.arg reference} has record format {.val {record$format}}, \\
         which this bmmtools does not know.",
        i = "It reads format {.val {1L}}."
      ),
      call = call
    )
  }
  columns <- c("implementation", "grainsize", "code_hash", "n_parameters")
  missing <- setdiff(columns, names(record$implementations))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.field implementations} of {.arg reference} lacks the column{?s} \\
       {.field {missing}}.",
      call = call
    )
  }
  if (!identical(record$model, model)) {
    cli::cli_abort(
      "{.arg reference} is a record of {.val {record$model}}, and the plan \\
       is for {.val {model}}.",
      call = call
    )
  }
  same_design <- identical(
    as.integer(c(record$design$n_subjects, record$design$n_trials)),
    c(design$n_subjects, design$n_trials)
  )
  if (!same_design) {
    cli::cli_abort(
      c(
        "{.arg reference} was run at {record$design$n_subjects} subjects x \\
         {record$design$n_trials} trials, and this call at \\
         {design$n_subjects} x {design$n_trials}.",
        i = "A ratio between two designs compares data sets as well as \\
             programs; give the reference's {.arg design}."
      ),
      call = call
    )
  }
  wanted <- paste0("current:", threads)
  absent <- setdiff(wanted, record$implementations$implementation)
  if (length(absent) > 0L) {
    cli::cli_abort(
      "{.arg reference} has no implementation {.val {absent}}; \\
       it was run with {.val {record$implementations$implementation}}.",
      call = call
    )
  }
  no_code <- setdiff(wanted, names(record$stan_code))
  if (length(no_code) > 0L) {
    cli::cli_abort(
      "{.field stan_code} of {.arg reference} has no program for \\
       {.val {no_code}}.",
      call = call
    )
  }
  if (length(record$inits) < rounds) {
    cli::cli_abort(
      "{.arg reference} holds initial values for {length(record$inits)} \\
       round{?s}, and this call runs {rounds} \\
       ({.arg runs} + {.arg warmup_runs}).",
      call = call
    )
  }
  invisible(record)
}

# compiles once per program and thread setting: cmdstanr reuses the executable
# of a file whose code it has compiled, so only the first round pays the compile
fit_stan_program <- function(stan_code, data, init, seed, chains, iter,
                             warmup, threads) {
  rlang::check_installed("cmdstanr", "to fit a benchmark's Stan program.")
  threaded <- threads > 1L
  model <- cmdstanr::cmdstan_model(
    cmdstanr::write_stan_file(stan_code),
    cpp_options = if (threaded) list(stan_threads = TRUE) else list(),
    quiet = TRUE
  )
  model$sample(
    data = data, init = init, seed = seed, chains = chains,
    parallel_chains = chains,
    threads_per_chain = if (threaded) threads else NULL,
    iter_warmup = warmup, iter_sampling = iter - warmup, thin = 1L,
    save_warmup = TRUE, refresh = 0L, show_messages = FALSE
  )
}

#' Judge the current code against the published one
#'
#' `r lifecycle::badge("experimental")`
#'
#' One row per thread count: the ratio of the current code's cost or rate
#' over the published reference's, fitted side by side in one
#' [benchmark_model()] call, and whether it stays within `bar`.
#'
#' @param x A [benchmark_model()] result run with a `reference`.
#' @param bar How much worse the current code may be: a cost may be at most
#'   `bar` times the reference's, a rate at least `1 / bar` times.
#' @param metric The column judged: `"us_per_gradient"`, the cost per
#'   gradient, by default, or another time or cost column of `x` measured
#'   per round (not `compile_seconds`), or one of the four ESS rates. A
#'   cost passes when the ratio is at most `bar`. A rate passes when the
#'   ratio is at least `1 / bar`. An ESS rate varies far more between runs
#'   than the cost per gradient, through the sampler's own Monte Carlo
#'   error, and needs many more runs to be judged.
#' @param ci_level The level of the ratio's interval.
#'
#' @return A tibble, one row per thread count: `threads`, `metric`,
#'   `ratio` (current over reference, the geometric mean of the per-round
#'   ratios), `ci_low`, `ci_high`, `n_pairs`, `ci_method`, `sigma_log`
#'   (the standard deviation of the log ratios, `NA` below two pairs),
#'   `p_pass_unchanged`, `bar`, `pass` (`ratio <= bar` for a cost,
#'   `ratio >= 1 / bar` for a rate) and `note`, which for a rate says that
#'   it was judged at or above `1 / bar`.
#'
#' @details
#' The ratio is taken within each round, between implementations fitted
#' on the same machine in rotated order, so it does not depend on the
#' machine the reference was published from.
#'
#' `p_pass_unchanged` is `pnorm(log(bar) / (sigma_log / sqrt(n_pairs)))`:
#' the probability that an unchanged model passes, given the spread this
#' call measured between its own rounds, for a cost and for a rate alike.
#' It is `NA` with one pair, and at a `bar` of 1 with no spread. It says
#' what the run's own spread
#' allows, so every gate result states how likely it was to pass had
#' nothing changed. Below 0.99 a warning says the run is too noisy to
#' judge; more `runs` narrow it.
#'
#' Without a reference, `pass` is `NA` and `note` says so: the first
#' published record becomes the reference. `note` also names runs that did
#' not converge, a threaded implementation whose likelihood is one chunk,
#' and a reference whose program declares another number of parameters.
#'
#' @examples
#' \dontrun{
#' benchmark_gate(benchmark_model(plan, reference = published))
#' }
#'
#' @seealso [benchmark_model()]
#' @export
benchmark_gate <- function(x, bar = 1.2, metric = "us_per_gradient",
                           ci_level = 0.95) {
  record <- attr(x, "record")
  if (!inherits(x, "bmmtools_benchmark") || is.null(record)) {
    cli::cli_abort(
      c(
        "{.arg x} must be a {.fn benchmark_model} result, \\
         not {.obj_type_friendly {x}}.",
        i = "A {.fn benchmark} result carries no record to judge."
      )
    )
  }
  if (!is.numeric(bar) || length(bar) != 1L || !is.finite(bar) || bar <= 0) {
    cli::cli_abort("{.arg bar} must be a single positive number.")
  }
  directions <- benchmark_metric_direction()
  judged <- intersect(names(directions), names(x))
  if (!is.character(metric) || length(metric) != 1L || !metric %in% judged) {
    cli::cli_abort(c(
      "{.arg metric} must name a cost or a rate column of {.arg x}, \\
       not {.val {metric}}.",
      i = "Accepted: {.val {judged}}."
    ))
  }
  is_rate <- directions[[metric]] == "rate"
  bad_level <- !is.numeric(ci_level) || length(ci_level) != 1L ||
    is.na(ci_level) || ci_level <= 0 || ci_level >= 1
  if (bad_level) {
    cli::cli_abort("{.arg ci_level} must be a single number in (0, 1).")
  }
  recorded <- tibble::as_tibble(x)
  recorded <- recorded[!is_true_vec(recorded$warmup_run), , drop = FALSE]
  impl <- record$implementations
  summary <- record$summary
  current <- impl[impl$role == "current", , drop = FALSE]

  out <- dplyr::bind_rows(lapply(seq_len(nrow(current)), function(i) {
    k <- current$threads[[i]]
    mine <- paste0("current:", k)
    theirs <- paste0("reference:", k)
    has_reference <- theirs %in% impl$implementation
    notes <- c(
      if (!has_reference) "no published reference",
      if (is_rate) {
        paste0(
          "a rate: passes at a ratio of at least 1 / bar (",
          signif(1 / bar, 3), ")"
        )
      },
      if (nzchar(current$note[[i]])) current$note[[i]]
    )
    both <- summary$implementation %in% c(mine, theirs)
    not_converged <- sum(summary$n_not_converged[both])
    if (not_converged > 0L) {
      notes <- c(notes, paste0(
        not_converged, " of ", sum(summary$n_runs[both]),
        " recorded runs did not converge"
      ))
    }
    if (!has_reference) {
      return(tibble::tibble(
        threads = k, metric = metric, ratio = NA_real_, ci_low = NA_real_,
        ci_high = NA_real_, n_pairs = 0L, ci_method = "not measured",
        sigma_log = NA_real_, p_pass_unchanged = NA_real_, bar = bar,
        pass = NA, note = paste(notes, collapse = "; ")
      ))
    }
    published <- impl[impl$implementation == theirs, , drop = FALSE]
    if (!identical(published$n_parameters, current$n_parameters[[i]])) {
      notes <- c(notes, paste0(
        "the reference declares ", published$n_parameters,
        " parameters and the current code ", current$n_parameters[[i]]
      ))
    }
    numerator <- recorded[recorded$implementation == mine, , drop = FALSE]
    denominator <- recorded[recorded$implementation == theirs, , drop = FALSE]
    ratio <- paired_ratio(numerator, denominator, metric, ci_level)
    logs <- pair_log_ratios(numerator, denominator, metric)
    sigma_log <- if (length(logs) >= 2L) stats::sd(logs) else NA_real_
    # the same for a rate, whose pass region -log(bar) and above is the cost's
    # mirrored; NaN (no spread at a bar of 1) is not a probability
    p_pass <- stats::pnorm(log(bar) / (sigma_log / sqrt(ratio$n_pairs)))
    if (is.nan(p_pass)) p_pass <- NA_real_
    dplyr::bind_cols(
      tibble::tibble(threads = k, metric = metric),
      ratio,
      tibble::tibble(
        sigma_log = sigma_log,
        p_pass_unchanged = p_pass,
        bar = bar,
        pass = if (is_rate) ratio$ratio >= 1 / bar else ratio$ratio <= bar,
        note = paste(notes, collapse = "; ")
      )
    )
  }))
  noisy <- out$threads[is_true_vec(out$p_pass_unchanged < 0.99)]
  if (length(noisy) > 0L) {
    cli::cli_warn(c(
      "The run is too noisy to judge at {.val {noisy}} thread{?s}: an \\
       unchanged model would pass with a probability below 0.99.",
      i = "More {.arg runs} narrow the spread of the ratio."
    ))
  }
  out
}

#' Write a benchmark record where a card site can publish it
#'
#' `r lifecycle::badge("experimental")`
#'
#' Writes `<dir>/<card>/benchmark.rds`, the full record of a
#' [benchmark_model()] call, and `<dir>/<card>/benchmark-summary.csv`, one
#' row per implementation from the record's summary with the design, the
#' machine and the package versions. The folder is named for the card the
#' benchmark belongs to, which is the model's name unless `card` says
#' otherwise: two cards of one model, or a card named differently from its
#' model, each keep their own benchmark. The same result or record, or the
#' record read back with `readRDS()`, puts the benchmark on the card with
#' [render_card()] and into its summary with [write_card_summary()], whose
#' `card` names the same folder.
#'
#' @param x A [benchmark_model()] result, or its `record`.
#' @param dir The directory the card's folder is made in.
#' @param force Write a record that is not publishable: its CPU model, its
#'   number of cores or its load at the start is unknown, or that load is
#'   above half the cores.
#' @param card The card's name: lower-case letters, digits and
#'   underscores, starting with a letter. `NULL` takes the record's model
#'   name. The record itself does not store it.
#'
#' @return The two paths, invisibly.
#'
#' @examples
#' \dontrun{
#' published <- benchmark_model(plan)
#' write_benchmark_record(published, "cards")
#' # the benchmark of a card named differently from its model, written to
#' # cards/sdm_laplace/
#' write_benchmark_record(published, "cards", card = "sdm_laplace")
#' }
#'
#' @seealso [benchmark_model()], [render_card()], [write_card_summary()]
#' @export
write_benchmark_record <- function(x, dir, force = FALSE, card = NULL) {
  record <- check_published_benchmark(x, arg = "x")
  if (!is.character(dir) || length(dir) != 1L || is.na(dir)) {
    cli::cli_abort(
      "{.arg dir} must be a single path, not {.obj_type_friendly {dir}}."
    )
  }
  if (!is.logical(force) || length(force) != 1L || is.na(force)) {
    cli::cli_abort("{.arg force} must be {.code TRUE} or {.code FALSE}.")
  }
  card <- if (is.null(card)) {
    record$model
  } else {
    check_card_name(card, "the model's name")
  }
  if (!isTRUE(record$machine$publishable) && !force) {
    cli::cli_abort(c(
      "The record is not publishable: \\
       {record$machine$unpublishable_reason}.",
      i = "A published number needs a known machine at low load; \\
           {.code force = TRUE} writes it anyway."
    ))
  }
  folder <- file.path(dir, card)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  rds <- file.path(folder, "benchmark.rds")
  csv <- file.path(folder, "benchmark-summary.csv")
  saveRDS(record, rds)
  machine <- record$machine[rep(1L, nrow(record$summary)), , drop = FALSE]
  table <- dplyr::bind_cols(
    tibble::tibble(
      model = record$model,
      n_subjects = record$design$n_subjects,
      n_trials = record$design$n_trials,
      rows = record$rows
    )[rep(1L, nrow(record$summary)), ],
    record$summary,
    machine
  )
  utils::write.csv(table, csv, row.names = FALSE)
  invisible(c(rds = rds, csv = csv))
}

# The fields of a benchmark record that the card, the card summary and the
# CSV read, by part of the record. `summary` is what the card summary
# publishes per implementation; the card also prints `summary_counts`
published_benchmark_fields <- function() {
  list(
    record = c("model", "design", "rows", "machine", "summary"),
    design = c("n_subjects", "n_trials"),
    machine = c(
      "cpu_model", "cores", "cmdstan_version", "timestamp", "load_start",
      "load_end", "publishable", "unpublishable_reason", "bmm_version",
      "bmm_ref"
    ),
    summary = c(
      "implementation", "threads", "us_per_gradient_median",
      "us_per_gradient_mad", "us_per_gradient_warmup_median",
      "ess_bulk_per_chain_sec_sampling_median",
      "ess_tail_per_chain_sec_sampling_median", "speedup"
    ),
    summary_counts = c("n_runs", "n_converged", "n_error")
  )
}

# The record a benchmark is published from: a benchmark_model() result or its
# record, as readRDS() gives it back. An object with none of a record's fields
# is not a record; a record that lacks some has every missing one named, never
# filled with a default. With a validation result, the record must be of the
# result's model and bmm build, so a card never shows the timing of another
# program.
check_published_benchmark <- function(x, result = NULL, arg = "benchmark",
                                      call = rlang::caller_env()) {
  accepted <- "a {.fn benchmark_model} result or its record"
  fields <- published_benchmark_fields()
  record <- if (inherits(x, "bmmtools_benchmark")) attr(x, "record") else x
  is_record <- is.list(record) && !is.data.frame(record) &&
    any(fields$record %in% names(record))
  if (!is_record) {
    cli::cli_abort(
      paste0(
        "{.arg {arg}} must be ", accepted, ", not {.obj_type_friendly {x}}."
      ),
      call = call
    )
  }
  missing <- setdiff(fields$record, names(record))
  needed <- list(
    design = fields$design,
    machine = fields$machine,
    summary = c(fields$summary, fields$summary_counts)
  )
  for (part in intersect(names(needed), names(record))) {
    absent <- setdiff(needed[[part]], names(record[[part]]))
    if (length(absent) > 0L) missing <- c(missing, paste0(part, "$", absent))
  }
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {arg}} lacks the {cli::qty(length(missing))}field{?s} \\
         {.field {missing}}.",
        i = paste0(
          "It must be ", accepted, ", as {.fn readRDS} gives back the \\
           {.file benchmark.rds} of {.fn write_benchmark_record}."
        )
      ),
      call = call
    )
  }
  if (is.null(result)) {
    return(record)
  }
  model <- result$plan$model_name
  if (!identical(record$model, model)) {
    cli::cli_abort(
      "{.arg {arg}} is a record of {.val {record$model}}, and the result is \\
       of {.val {model}}.",
      call = call
    )
  }
  ran <- run_versions(result$run_info)[c("bmm_version", "bmm_ref")]
  benchmarked <- c(
    bmm_version = string_or_na(record$machine$bmm_version),
    bmm_ref = string_or_na(record$machine$bmm_ref)
  )
  if (!identical(ran, benchmarked)) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    builds <- vapply(list(benchmarked, ran), function(v) {
      if (is.na(v[["bmm_ref"]])) {
        v[["bmm_version"]]
      } else {
        paste0(v[["bmm_version"]], " at ", v[["bmm_ref"]])
      }
    }, character(1))
    cli::cli_abort(
      c(
        "{.arg {arg}} was run with bmm {builds[[1]]}, and the result \\
         with bmm {builds[[2]]}.",
        i = "A card shows the timing of the build it validates."
      ),
      call = call
    )
  }
  record
}
