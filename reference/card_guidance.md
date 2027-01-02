# What each design of a validation supports

**\[experimental\]**

## Usage

``` r
card_guidance(result)
```

## Arguments

- result:

  A `bmmtools_validation`, as
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  returns it.

## Value

A tibble with one row per design and item, with the columns `condition`
(the design as `"<subjects> x <trials>"`), `n_subjects`, `n_trials`,
`purpose`, `term`, `metric`, `value` and `label`. The values are rows of
the result's
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md):

- `"population means"`: `ci_width`, the mean width of the interval on
  each population parameter, on its natural scale.

- `"correlations"`: per between-subject correlation, `ci_width`, `power`
  (the share of fits whose interval excludes 0, for a correlation that
  is not 0) and `false_positive_rate` (the same share, for a correlation
  that is 0).

- `"subject estimates"`: `r_median`, the median over replications of the
  correlation of the subject estimates with their true values, for each
  parameter that varies between subjects (see
  [summary()](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_recovery.md)).

- `"sampling"`: `n_cells`, the fits of the design,
  `n_failed_rhat_divergent`, those over the Rhat or divergence bar or
  without a fit, and `n_low_ess_only`, those that fail on the effective
  sample size alone.

A row whose value is not defined is kept with `NA`: the power of a
correlation that is 0, the false-positive rate of one that is not.

`label` is set on the `r_median` rows only: `"good"` from 0.90,
`"adequate"` from 0.80, `"limited"` from 0.70, `"not recommended"`
below, and `NA` where `r_median` is `NA`. The attribute `"digits"`
gives, for each `r_median` row, the significant digits at which the
value prints with its own label (three, or more where rounding to three
would cross a cut point: 0.79985 is not printed as 0.8), and `NA` for
every other row.

A result stored before the guidance was recorded gives the items its
stored numbers hold, with a message that the table is incomplete;
[`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
computes the full table from its stored stages, without a fit.

## Details

Per design of the plan's grid, the numbers a reader needs to choose a
design for a purpose: how wide the interval on a population mean is, how
well a between-subject correlation is estimated and detected, how
closely the subject estimates follow the true values, and how many fits
had sampling problems. Nothing here gates the headline; the verdicts are
in
[`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md).

## Reading the labels

A correlation of estimates with true values grows with the spread of the
true values: the same design measures a population that differs more
between subjects better. The labels therefore hold for the
between-subject SDs the plan simulates (`plan$sds`), and a study of a
population with less spread needs more than the label suggests.

## See also

[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
which stores it as `guidance`;
[`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md).

## Examples

``` r
if (FALSE) { # \dontrun{
result <- run_validation(plan, "validation/ezdm")
card_guidance(result)
} # }
```
