# Run a validation plan

**\[experimental\]**

## Usage

``` r
run_validation(
  plan,
  dir,
  previous = NULL,
  refit = c("on_change", "never", "always"),
  workers = NULL,
  ...,
  .fitter = NULL
)
```

## Arguments

- plan:

  A `bmmtools_validation_plan`.

- dir:

  The directory every stage caches under, created if missing.

- previous:

  `NULL`, or an earlier result to compare with: a `bmmtools_validation`,
  its `result.rds`, or the directory it was run in. The comparison is
  the result's `changes`.

- refit:

  `"on_change"` (the default) reruns a stage when its inputs differ from
  those of its stored result, or when it has none; `"never"` reads what
  is stored and marks every stage without a stored result `"skipped"`;
  `"always"` reruns every stage, with `refit = "always"` for the prior
  fits of
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  and [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md).
  A rerun recovery stage passes `refit = "on_change"` to
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md):
  a cell whose stored simulation differs from the plan's values is
  simulated and fitted again, and the other cells are read from their
  cache keys; delete `<dir>/recovery/cells` to refit them all.

- workers:

  Where the calibration's data-set fits and the recovery cells are
  fitted. `NULL`, the default, or `1` fits the cells one after another
  in this session, and the calibration on the
  [`future::plan()`](https://future.futureverse.org/reference/plan.html)
  you have set. A count of 2 or more starts that many local workers (a
  [future::multisession](https://future.futureverse.org/reference/multisession.html)
  plan) when the first of the two stages runs, for both, and stops them
  when the call ends; a run whose stages are all read starts none.
  `"plan"` uses the workers of the plan you have set for both. The prior
  check and the agreement stay single fits in this session. The bmm and
  brms options of this session apply on the workers, and a calibration
  fit on a worker with another bmm, brms or Stan toolchain fails; the
  recovery cells are fitted as
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  fits them ("Workers in one session"). Every stage's result and key are
  those of a run without `workers`; the run-info rows record the
  backend, the workers (asked for in the start row, started in the end
  row, 0 when every stage was read) and the process mark.

- ...:

  Passed to the fitter of every stage, after the plan's sampler lists,
  so an argument given here wins (`backend`, `iter`, `refresh`, ...).
  The arguments
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md)
  refuses in its `...`, such as `cores`, do not reach the calibration. A
  `prior`, or an abbreviation of it such as `pri`, is refused, here and
  in the plan's sampler lists: the calibration's prior is the plan's
  `sbc$prior`, and the recovery stage fits under bmm's default priors.

- .fitter:

  The fitting function of every stage,
  [`bmm::bmm()`](https://venpopov.com/bmm/reference/bmm.html) by
  default. Tests inject a stand-in so that nothing is compiled.

## Value

A `bmmtools_validation`: a list with `plan`; `run_info`, the
[`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
rows written when the run started and ended, with `model_version`,
`contract_version` (of bmm's `model_spec()`, `NA` for a bmm without it)
and `prior_set_version` (the version of bmm's default priors, `NA` until
bmm records one), as the bmm of the run describes the model, and `when`,
the elapsed `seconds`, `backend`, `workers` and `process_mark` (see
`workers` and
[`grid_processes()`](https://www.gfrischkorn.org/bmmtools/reference/grid_processes.md));
`generator`, where the data came from (`"adapter:<name>"`,
`"bmm::simulate_data"` or `"user"`); `stages`, a tibble with one row per
stage (`stage`, `order`, `title`, `required`, `status`, `issue`,
`reason`, `started`, `finished`, `seconds`, `resumed`, `message`,
`warnings`); one element per stage holding its result object as the
stage function returned it, or `NULL`; `numbers`, the
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md)
tibble; `reference_trials`, the number of trials from which bias and
computation are judged (the plan's `reference_trials`, or the grid's
second smallest number of trials); `compared_cell`, the recovery cell
the agreement stage compared with the plan's reference (a list of
`condition`, `n_subjects`, `n_trials` and `replication`; absent for a
result without an agreement stage); `guidance`, the
[`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)
tibble; `verdicts`, the
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md);
`headline`, a list with `state` (`"validated"`, `"not validated"`,
`"not judged"` or `"incomplete"`), `stages` (the stages the state names)
and `text`; and `changes`, the
[`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md)
of `previous` and this run, or `NULL`. The same object is written to
`<dir>/result.rds`. A result has no `judged_by` until
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
recomputes its numbers, guidance, verdicts and headline.

## Details

Executes a
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
stage by stage into `dir`, where every stage keeps its result and its
status. A rerun reads the stages whose inputs have not changed and runs
the rest, so an interrupted run is resumed by calling it again.

## Stages

`status` is `"ok"`; `"failed"`, with the condition message in `message`;
`"skipped"`, when a stage it reads produced nothing or `refit = "never"`
found nothing stored; `"stale"`, when `refit = "never"` read a result
made from other inputs or software versions than this plan's (the result
is kept, but it is not this plan's); or the plan's own status for a
stage that does not run (`"not built"`, `"not applicable"`,
`"excluded"`).
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
adds `"not run"`: the run had no such stage, and the bmmtools that
judged it again has it. A failed stage is never an error of
`run_validation()`.

The headline is `"incomplete"` while a required stage is not `"ok"`,
other than one that is `"not built"`, `"not run"` or `"not applicable"`;
`"not validated"` when a criterion of a stage that gates the headline
failed; `"not judged"` when none failed but one could not be evaluated
(a response without a known range, say); and `"validated"`, printed with
the plan version and hash, only when every such criterion was evaluated
and met. A stage gates the headline when it is required, except the
prior predictive check, identifiability and the data requirements,
unless the plan's `gating` says otherwise (see
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md));
a required stage that does not gate must still run for the run to be
complete, and its verdicts are reported. With fewer replications per
design than the plan's `reps_min` (10), the recovery stage is not
judged, and the headline is "not judged".

What each stage runs:

- `run_record`:
  [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md),
  written to `<dir>/run-info.rds` before any other stage and again, with
  the end row, after the last.

- `prior_predictive`:
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  on data simulated at the plan's prior-check design point, under bmm's
  default priors and, when the calibration has its own, under that one
  too.

- `sbc`:
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) at
  the plan's design point under the plan's prior.

- `recovery`:
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  over the plan's grid at the population, SD and subject levels, with
  the model correlations where there are at least two subject-varying
  parameters, every cell gated by
  [`check_convergence()`](https://www.gfrischkorn.org/bmmtools/reference/check_convergence.md)
  and contracted against a prior-only fit (`prior_sd = "fit"`).

- `computation`, `identifiability`, `individual_differences`: tables
  read off the recovery grid's cells and summary.

- `data_requirements`: the read-off,
  [`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
  of the subject-level `r_low` along `n_trials` at the plan's
  `read_off_n_subjects`, at `read_off_r_low` and at 0.70 and 0.90; one
  row per subject-varying parameter and threshold with `n_subjects`,
  `term`, `threshold`, `smallest` and `status`. It has no coverage
  condition of its own (see
  [`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md)).

- `agreement`:
  [`cross_check()`](https://www.gfrischkorn.org/bmmtools/reference/cross_check.md)
  of the fit of the largest design's first fitted replication against
  the plan's reference. The card and the summary name the reference and
  that replication.

- `posterior_checks`:
  [`check_loo()`](https://www.gfrischkorn.org/bmmtools/reference/check_loo.md),
  [`check_prior_sensitivity()`](https://www.gfrischkorn.org/bmmtools/reference/check_prior_sensitivity.md)
  and
  [`check_pp()`](https://www.gfrischkorn.org/bmmtools/reference/check_pp.md)
  on one stored fit of the recovery grid per design (the lowest
  replication whose fit is stored), fitting nothing new; a list of three
  tibbles, `loo`, `sensitivity` and `pp`, each with the design as
  `condition`, the `replication` and the check's columns (`loo` also
  `n_subjects`), and `note`, the message of a check that failed on that
  fit (or, for `pp`, what
  [`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html) said). A
  check that fails on one fit does not fail the stage. The draws of
  [`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html) are taken
  under the plan's posterior-checks seed.

## Resuming

A stage's inputs are the plan fields it reads, its seed, the `...` of
the call but `cores`, `refresh` and `silent` (which change how a fit
runs and what it prints, not its draws; `threads` is an input), the
fitter, the versions of bmm, brms, bmmtools, the Stan toolchain (and SBC
for the calibration, loo and priorsense for the posterior checks) and,
for a stage read off the grid, the grid's inputs. They are hashed into
the stage's status file, and a stage is read rather than rerun while its
hash is unchanged and its status is `"ok"`, so a new bmm release reruns
every stage. `workers` is not an input either: a run resumed with other
workers, or with fewer `cores` to make room for them, reads every stage.
A grid with failed cells is rerun, which retries those cells and reads
the others from their cache, and a stage read off the grid is computed
again whenever the grid was not read. The whole plan is written to
`<dir>/plan.rds`; a plan whose hash differs from the stored one is
announced and replaces it.

## See also

[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md),
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md),
[`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md),
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md),
[`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md),
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md).

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- validation_plan("ezdm", seed = 20261024)
result <- run_validation(plan, "validation/ezdm")
result
verdict_table(result)
} # }
```
