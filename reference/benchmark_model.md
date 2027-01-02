# Benchmark one model on a fixed design

**\[experimental\]**

## Usage

``` r
benchmark_model(
  plan,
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
  .metrics = NULL
)
```

## Arguments

- plan:

  A
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md).
  The model, the formula and the generating values come from it, so the
  benchmark measures the model the card validates.

- design:

  `list(n_subjects =, n_trials =)`, the design of the one data set every
  round fits. `NULL` takes the `benchmark$design` of the model's
  [`validation_defaults()`](https://www.gfrischkorn.org/bmmtools/reference/validation_defaults.md)
  entry, 20 subjects by 100 trials.

- threads:

  Thread counts per chain. Each is an implementation of its own: `1`
  fits without threading, `k > 1` with
  `brms::threading(k, static = TRUE)`, the mode whose results repeat at
  a seed.

- runs:

  Recorded rounds.

- warmup_runs:

  Leading rounds that are run, returned and left out of the record's
  summary and of
  [`benchmark_gate()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_gate.md);
  the first one also compiles each program.

- seed:

  One whole number; `NULL` takes the plan's seed. The data set is
  simulated once under it. Round r fits every implementation with the
  sampler seed `seed + r - 1` and initial values drawn under that seed
  by bmm's own initial-value function.

- reference:

  `NULL`, or the `record` of an earlier call (as
  [`write_benchmark_record()`](https://www.gfrischkorn.org/bmmtools/reference/write_benchmark_record.md)
  stores it). Each thread count then gains an implementation
  `"reference:<k>"` that fits the record's Stan program on the record's
  data from the record's initial values, rotated with the current code.
  The record must be of the same model and design, and hold initial
  values for at least as many rounds.

- chains, iter, warmup:

  The sampler, the same for every implementation: `iter` counts warmup
  and sampling iterations together. Warmup draws are saved, so that the
  warmup-phase cost per gradient is known, and draws are never thinned:
  a plan whose sampler thins is refused.

- on_error:

  As in
  [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md).

- .fitter:

  The function that fits one program, for tests: it is called with
  `stan_code`, `data`, `init` (one list per chain), `seed`, `chains`,
  `iter`, `warmup` and `threads`. By default the program is compiled
  once with cmdstanr and sampled, which needs the cmdstanr package and
  CmdStan; the program is built with bmm and brms alone, as the cmdstanr
  backend would get it.

- .metrics:

  As in
  [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md);
  [`benchmark_metrics()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_metrics.md)
  by default.

## Value

A
[`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)
result, one row per run, with the implementations `"current:<k>"` and
`"reference:<k>"` and `fit_threads` set to each implementation's thread
count. The attribute `record` is a list:

- `model`, `plan_hash`, `design`, `rows` (data rows), `seed`, `seeds`
  (one per round) and `sampler`;

- `implementations`: one row per implementation with `implementation`,
  `role`, `threads`, `grainsize` (`NA` without threading), `code_hash`,
  `n_parameters` (scalar parameters the program declares) and `note`;

- `stan_code` (per implementation), `standata` (the data without
  threading) and `inits` (per round, one list per chain), so that a
  later call can fit the same program on the same data from the same
  start without the bmm build that made it;

- `machine`: the
  [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
  row at the start without the host name, `load_start` and `load_end`
  (the 1-minute load before the first run and after the last, `NA` where
  it cannot be read), `publishable` and `unpublishable_reason`;

- `summary`: one row per implementation with the recorded runs
  (`n_runs`, `n_converged`, `n_not_converged`, `n_error`), the median
  and MAD of `us_per_gradient`, `us_per_gradient_warmup`,
  `ess_bulk_per_chain_sec_sampling` and
  `ess_tail_per_chain_sec_sampling`, and `speedup` with `speedup_low`
  and `speedup_high`, the paired ratio of the one-thread cost per
  gradient over this implementation's;

- `format` and `bmmtools_version`.

## Details

Fits the model a
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
validates, on one data set of a fixed design, in rotated rounds per
thread count, and returns every run with a record that can be published
beside the card and used as the reference of a later call. The current
code and, with a `reference`, the published code are fitted by the same
route (the Stan program, its data and its initial values through
cmdstanr), so that a ratio between them compares programs.
[`benchmark_gate()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_gate.md)
judges that ratio.

A record is publishable when the machine names its CPU and its cores and
its 1-minute load at the start is at most half its cores. The load at
the end includes the benchmark's own chains and is reported, not judged.
Inside a sandbox that hides the machine, the record is not publishable;
the ratios of
[`benchmark_gate()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_gate.md)
are taken within one call and are still judged.

Short runs often fall below the convergence bar on effective sample
size. They are kept and counted, per implementation, in the record's
summary, and
[`benchmark_gate()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_gate.md)
names the count in its `note`; no warning is raised for them. Calling
[`summary()`](https://rdrr.io/r/base/summary.html) on the result warns
as it does for any
[`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md).

A threaded implementation is noted when the data have no more rows than
brms's grainsize: the likelihood is then one chunk, so threading does
not split it. This is common for a model fitted to one aggregated row
per subject.

## See also

[`benchmark_gate()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_gate.md),
[`write_benchmark_record()`](https://www.gfrischkorn.org/bmmtools/reference/write_benchmark_record.md),
[`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- validation_plan("mixture2p", seed = 1)
published <- benchmark_model(plan)
write_benchmark_record(published, "cards")
later <- benchmark_model(
  plan,
  reference = readRDS("cards/mixture2p/benchmark.rds")
)
benchmark_gate(later)
} # }
```
