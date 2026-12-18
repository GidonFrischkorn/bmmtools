# Write the data of a recovery grid's cell explorer as JSON

**\[experimental\]**

## Usage

``` r
write_explorer_data(x, path, run_info = attr(x, "run_info"), model = NULL)
```

## Arguments

- x:

  A `bmmtools_recovery` from
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md),
  with the grid and the cells it carries. For a validation result, give
  `result$recovery`.

- path:

  The `.json` file to write. Its directory is created if missing, and an
  existing file is replaced.

- run_info:

  The run record of the grid: a data frame shaped as
  [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
  returns it, or `NULL` for none. For a validation result, give
  `result$run_info`.

- model:

  The model's name, a string, or `NULL`.

## Value

`path`, invisibly.

## Details

Writes what a page needs to show one design of a recovery grid at a
time: every fit's estimate against its truth, the summary numbers of
each design, and the design profiles of
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
with their bars, so that the page can mark the chosen design on the
profile. The ezdm recovery article embeds such a file in its cell
explorer.

The file is read off `x` and `run_info` only: no bmm function is called,
and the bars are those
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
draws, computed by the same code.

## The file

A JSON object with, in this order: `schema_version` (`"1"`), `model`,
`bmm_version`, `bmm_ref` and `bmmtools_version` (of the run, from the
start row of `run_info`), `generated` (the date the file was written),
`written_by` (the bmmtools that wrote it), `design`, `terms`,
`ci_level`, `summary`, `profiles`, `fits`, `correlations`, `cells` and
`run_record`.

Tables are written by column: an object whose keys are the column names
and whose values are arrays of equal length, so that row `i` of a table
is element `i` of each array.

- `design`: `columns`, the names of the grid's design columns, and
  `rows`, a table of `condition` and those columns, one row per design.

- `terms`: per level, in the order `population`, `sd`, `subject`,
  `correlation` (those `x` has), the terms in the model's order.

- `ci_level`: the nominal mass of the intervals, `null` when the rows
  hold several.

- `summary`:
  [summary()](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_recovery.md)
  of `x` without its `ci_level` column, one row per design, level and
  term.

- `profiles`: `level`, the design columns, `term`, `metric`, `value`,
  `lower` and `upper`: the points and bars of
  [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  for each level with its default metrics, and for `pass_rate` and
  `fit_seconds` (level `"cells"`, term `null`; `fit_seconds` only where
  the cells record a time). The section "Error bars" of
  [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  says where each bar comes from.

- `fits`: `condition`, `replication`, `level`, `term`, `id`,
  `true_value`, `estimate`, `ci_low`, `ci_high`, `covered`, one row per
  row of `x`.

- `correlations`: the model correlations
  [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  draws, with `condition`, `replication`, `term`, `true_value`,
  `estimate`, `ci_low`, `ci_high`, `covered`; `null` when the grid has
  none.

- `cells`: `condition`, `replication`, `converged`, `failed` and
  `fit_seconds`, one row per fit of the designs whose cells
  [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  draws for `x`: every replication of each design `x` holds, and the
  designs whose fits all errored (its details say which).

- `run_record`: the rows of `run_info`, with the columns
  [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  publishes; no host name, process mark, seed or file name.

The values of the design columns are written as they are, so that a
design is found by its values; every other number has 4 significant
digits. Missing values and non-finite numbers are `null`. The rules of
[`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
for a new key and for `schema_version` apply: a reader should ignore
keys it does not know, and removing or renaming a key, changing its type
or the meaning of a value changes `schema_version`.

## Requirements

The jsonlite package.

## See also

[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
for the profiles,
[`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
for the summary of a validation card.

## Examples

``` r
path <- tempfile(fileext = ".json")
write_explorer_data(recovery_mixture2p, path, model = "mixture2p")
data <- jsonlite::read_json(path)
names(data)
#>  [1] "schema_version"   "model"            "bmm_version"      "bmm_ref"         
#>  [5] "bmmtools_version" "generated"        "written_by"       "design"          
#>  [9] "terms"            "ci_level"         "summary"          "profiles"        
#> [13] "fits"             "correlations"     "cells"            "run_record"      
data$terms
#> $population
#> $population[[1]]
#> [1] "kappa"
#> 
#> $population[[2]]
#> [1] "thetat"
#> 
#> 
#> $subject
#> $subject[[1]]
#> [1] "kappa"
#> 
#> $subject[[2]]
#> [1] "thetat"
#> 
#> 
```
