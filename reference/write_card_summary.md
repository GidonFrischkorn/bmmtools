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

  `NULL`, the only value so far. The key `benchmark` is written as
  `null`.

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
file was written), `written_by` (the bmmtools that wrote it), `plan`
(`version`, `hash`, `seed`, `defaults`, `generator`), `headline`
(`state`, `stages`, `text`, as
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
stored them), `stages`, `data_requirements`, `run_record`, `changes` and
`benchmark`.

`stages` holds every stage of the plan in card order, also those that
did not run. Each has `stage`, `title`, `order`, `required`, `gates`
(whether its verdicts enter the headline), `judged` (`false` for a stage
that reports numbers without a criterion: the run record, the agreement
and the posterior checks), `status`, `reason` (why a stage is not
`"ok"`), `verdict`, `seconds` and `finished` (of the run that made the
stage), `resumed`, `verdicts` (the rows of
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

`run_record` has one object per
[`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
row of the run (its start and its end), without the host name or the
process mark. Its `seconds` are those of the last call to
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
which for a resumed run is not what the card cost; the stages' `seconds`
are. `changes` is `null` unless the run was compared with an earlier
one; then it counts the numbers compared and the numbers that moved (see
[`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md)).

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
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md).

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- validation_plan("ezdm", seed = 2026)
result <- run_validation(plan, "validation/ezdm")
write_card_summary(result, "site/cards/ezdm.json")
} # }
```
