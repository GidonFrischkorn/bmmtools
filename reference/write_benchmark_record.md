# Write a benchmark record where a card site can publish it

**\[experimental\]**

## Usage

``` r
write_benchmark_record(x, dir, force = FALSE, card = NULL)
```

## Arguments

- x:

  A
  [`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
  result, or its `record`.

- dir:

  The directory the card's folder is made in.

- force:

  Write a record that is not publishable: its CPU model, its number of
  cores or its load at the start is unknown, or that load is above half
  the cores.

- card:

  The card's name: lower-case letters, digits and underscores, starting
  with a letter. `NULL` takes the record's model name. The record itself
  does not store it.

## Value

The two paths, invisibly.

## Details

Writes `<dir>/<card>/benchmark.rds`, the full record of a
[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
call, and `<dir>/<card>/benchmark-summary.csv`, one row per
implementation from the record's summary with the design, the machine
and the package versions. The folder is named for the card the benchmark
belongs to, which is the model's name unless `card` says otherwise: two
cards of one model, or a card named differently from its model, each
keep their own benchmark. The same result or record, or the record read
back with [`readRDS()`](https://rdrr.io/r/base/readRDS.html), puts the
benchmark on the card with
[`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
and into its summary with
[`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md),
whose `card` names the same folder.

## See also

[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md),
[`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md),
[`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)

## Examples

``` r
if (FALSE) { # \dontrun{
published <- benchmark_model(plan)
write_benchmark_record(published, "cards")
# the benchmark of a card named differently from its model, written to
# cards/sdm_laplace/
write_benchmark_record(published, "cards", card = "sdm_laplace")
} # }
```
