# Write the summary of a validation card as JSON

**\[experimental\]**

## Usage

``` r
write_card_summary(result, path, card = NULL, benchmark = NULL)
```

## Arguments

- result:

  A `bmmtools_validation`, its `result.rds`, or the directory it was run
  in.

- path:

  The `.json` file to write. Its directory is created if missing, and an
  existing file is replaced.

- card:

  The card's name: lower-case letters, digits and underscores, starting
  with a letter. `NULL` takes the file name of `path` without `.json`.

- benchmark:

  `NULL`, or a
  [`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
  result or its record (as
  [`readRDS()`](https://rdrr.io/r/base/readRDS.html) gives back the
  `benchmark.rds` of
  [`write_benchmark_record()`](https://www.gfrischkorn.org/bmmtools/reference/write_benchmark_record.md))
  of the same model, run with the same bmm version and commit as
  `result`. It fills the key `benchmark`, which is `null` without one.
  The record is not stored in `result`.

## Value

`path`, invisibly.

## Details

Writes what a validation card says to a JSON file a program can read:
the headline verdict, every stage with its verdict, criteria and
numbers, the data requirements, and the run record. It is meant to be
published beside the card, as `cards/<card>.json`.

The summary is read off the result only, as the card is: no bmm function
is called, so it describes the bmm the run had, not the one installed
now, and a summary can be written for an old result.

## The file

A JSON object with, in this order: `schema_version` (`"1"`), `card`,
`model` (the plan's model name), `model_version`, `bmm_version`,
`bmm_ref` (the commit of a bmm installed from GitHub),
`bmmtools_version` (the bmmtools of the run), `contract_version` (of
bmm's `model_spec()`), `prior_set_version`, `generated` (the date the
file was written), `written_by` (the bmmtools that wrote it),
`judged_by` (the bmmtools that computed the numbers and verdicts again
with
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md),
as the result stored it; `null` for a result never re-judged), `plan`
(`version`, `hash`, `seed`, `defaults`, `generator`,
`reference_trials`), `headline` (`state`, `stages`, `text`, as the
result stores them), `run_headline` (the same three of the headline the
run was given, which
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
keeps; `null` for a result never re-judged, or re-judged before that
headline was kept), `stages`, `data_requirements`, `guidance`,
`agreement`, `run_record`, `changes` and `benchmark`. `reference_trials`
is the number of trials from which bias and computation were judged, as
the result stored it; `null` for a result stored before it was recorded.

`stages` holds every stage of the plan in the order of
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md),
also those that did not run. Each has `stage`, `title`, `order`,
`required`, `gates` (whether its verdicts enter the headline), `judged`
(`false` for a stage that reports numbers without a criterion: the run
record, the agreement and the posterior checks), `status`, `reason` (why
a stage is not `"ok"`), `verdict`, `seconds` and `finished` (of the run
that made the stage), `resumed`, `verdicts` (the rows of
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md):
`criterion`, `value`, `pass`, `note`) and `numbers` (the rows of
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md):
`condition`, `level`, `term`, `metric`, `value`, `mcse`). `verdict` is
`null` for a stage that is not `"ok"` or has no verdict rows,
`"reported"` for a stage that is not judged, `"not met"` when a
criterion failed, `"not judged"` when one could not be evaluated, and
`"met"` otherwise.

`data_requirements` has `n_subjects` and `bar`, the plan's read-off
design and `r_low`, `grid_trials`, the numbers of trials in the grid,
`minimum_trials`, the smallest number of trials at which every
subject-varying parameter reaches the bar (`null` when one does not
within the grid, or the stage did not run), and `rows`, the stage's
read-off per parameter and threshold.

`guidance` has one object per row of
[`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)
as
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
stored it: `condition`, `purpose`, `term`, `metric`, `value` and
`label`. It is `null` for a result stored without the guidance, and an
empty array for a guidance with no rows.

`agreement` is `null` for a plan without a reference. Otherwise it names
the reference implementation the agreement stage compared the fit with:
`source`, `package`, `version`, `call` and `date`, each an array of the
distinct values of that column of the reference that are neither
missing, empty nor white space only, in order of appearance (an array
also when there is one, and an empty array when there is none). A `Date`
or time is written as its day (`YYYY-MM-DD`, in UTC). In all five a path
under a home or temporary directory is replaced by its file name, or by
`<path>` when that has no extension. Another local path can remain, such
as one on a shared or external drive: look for it before you publish the
file. `compared` is the recovery cell of that fit, with `condition` (the
design as the `numbers` rows of the stage label it), `n_subjects`,
`n_trials` and `replication`. `compared` is `null` when the stage did
not run or the result was stored without the cell;
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
records it. The reference's estimates are in the stage's `numbers`.

`run_record` has one object per
[`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
row of the run (its start and its end), without the host name or the
process mark. Its `seconds` are those of the last call to
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
which for a resumed run is not what the card cost; the stages' `seconds`
are. `changes` is `null` unless the run was compared with an earlier
one; then it counts the numbers compared and the numbers that moved (see
[`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md)).

`benchmark` is `null` unless a benchmark was given; then it has
`record`, the path of the benchmark's summary CSV under the site's root
(`cards/<card>/benchmark-summary.csv`, where
[`write_benchmark_record()`](https://www.gfrischkorn.org/bmmtools/reference/write_benchmark_record.md)
writes it when its `dir` is the site's `cards` folder and its `card` is
this summary's), `date` (the day the benchmark started, in UTC),
`machine` (`cpu_model`, `cores`, `cmdstan_version`, `load_start` and
`load_end`, the 1-minute load before the first run and after the last
(the end includes the benchmark's own chains), and `publishable`) and
`implementations`, one object per implementation with `implementation`,
`threads`, `us_per_gradient_median`, `us_per_gradient_mad`,
`us_per_gradient_warmup_median`,
`ess_bulk_per_chain_sec_sampling_median`,
`ess_tail_per_chain_sec_sampling_median` and `speedup`, copied from the
record's summary (see
[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)):
times in microseconds per gradient, rates in effective draws per chain
and second of sampling, and the speed-up as the cost per gradient at one
thread over this implementation's.

Missing values and non-finite numbers are `null`, numbers have 15
significant digits, and arrays stay arrays when they hold one element. A
reader should ignore keys it does not know: a new key does not change
`schema_version`; removing or renaming a key, changing its type or the
meaning of a value does.

## Requirements

The jsonlite package.

## See also

[`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md),
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md),
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md),
[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md).

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- validation_plan("ezdm", seed = 2026)
result <- run_validation(plan, "validation/ezdm")
write_card_summary(result, "site/cards/ezdm.json")
} # }
```
