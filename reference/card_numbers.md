# The numbers of a validation, one per row

**\[experimental\]**

## Usage

``` r
card_numbers(result)
```

## Arguments

- result:

  A `bmmtools_validation`.

## Value

A tibble with the columns `stage`, `condition` (the design as
`"<subjects> x <trials>"`, the prior set, `"all"`,
`"<subjects> subjects"` for the data requirements read-off, or `NA`),
`level` (the estimate level or the correlation estimator, or `NA`),
`term`, `metric`, `value` and `mcse`, the Monte Carlo standard error
where one follows from the stored results: binomial for a rate, at the
rate `(x + 1) / (n + 2)` so that a rate of 0 or 1 keeps an error above
0, `sqrt((rmse^2 - bias^2) / (n - 1))` for a bias, and the summary's own
for a mean z-score and its SD. `NA` elsewhere.

The agreement rows (`estimate`, `reference`, `bias`, `covered`) carry
the design of the fit that was compared with the reference as their
`condition`; the stage's `seconds` row has `NA`, and so do the agreement
rows when the result does not say which fit was compared.

The numbers the recovery and computation verdicts judge are rows of
their own: in recovery, `z_mean` of every population and SD parameter
over the fits from the reference design upward (condition
`"from <trials> trials"`), and `coverage` at level `"subject"` and
condition `"all"`, the mean over all fits of each fit's share of covered
subject intervals, with the SD of the shares between fits over the root
of their number as its error; in computation, `n_failed_rhat_divergent`
(cells over the Rhat or divergence bar, or without a fit) and
`n_low_ess_only` (cells that fail on the effective sample size alone) by
design, over `"all"` and from the reference design upward, where
`n_cells` and `rate_rhat_divergent`, the share of cells that pass, are
the computation verdict's.

The numbers
[`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)
selects are rows of their own too: in recovery, `r_median` of every
subject-level parameter by design (see
[summary()](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_recovery.md)),
and in the individual differences, `power` and `false_positive_rate` by
design. `power` and `false_positive_rate` carry a binomial error over
the replications; `r_median` carries none (`mcse` is `NA`).

## Details

The results a validation card gives by design, parameter or check, in
one long tibble, so a card can be checked against it and two runs
compared with
[`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md).
The single estimates and intervals a card also shows are in the result's
`recovery`.

## See also

[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
which stores it as `numbers`;
[`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md).
