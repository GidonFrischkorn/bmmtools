# Posterior predictive p-values of one fit

**\[experimental\]**

## Usage

``` r
check_pp(fit, ...)

# Default S3 method
check_pp(fit, ...)

# S3 method for class 'brmsfit'
check_pp(fit, ndraws = NULL, seed = NULL, ...)
```

## Arguments

- fit:

  A `brmsfit`, and so also a `bmmfit`.

- ...:

  Passed to methods.

- ndraws:

  The number of posterior draws
  [`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html) uses;
  `NULL`, the default, uses all of them.

- seed:

  `NULL` or a number: the posterior predictive draws, and the subset of
  posterior draws when `ndraws` is set, are sampled under it, without
  changing the session's random state.

## Value

A tibble with one row per observable and statistic: `observable`,
`statistic`, `observed`, `replicated`, `ppp`, `ndraws` and `source`. For
a model [`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html)
covers, the rows of its `T1` (the mean structure) and `T2` (the
covariance structure across participants) with `source` `"bmm::ppp"`.
For any other model one row per observable with `statistic`, the values
and `source` `NA`: the observable is named, no number is claimed. The
attribute `note` holds what
[`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html) said: why it
gave no numbers, or a message such as participants it left out; `NA`
when it said nothing. A `brmsfit` that is not a bmm fit is not passed to
[`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html), which
covers bmm fits only, and the note says so.

## Details

Names the observables of a bmm fit that a posterior predictive check
compares and, for a model bmm computes them for, returns
[`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html)'s
discrepancy statistics and their posterior predictive p-values.

The observables are those bmm's `pp_check_vars()` lists for the model,
or the response variable when it lists none. Which models
[`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html) covers is
asked of bmm by calling it, so a model bmm adds is picked up without a
change here. Any other error from
[`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html) is raised,
so a covered model whose check fails is not reported as uncovered. The
graphical check, `pp_check()`, carries no number and is not called.

## See also

[`check_loo()`](https://www.gfrischkorn.org/bmmtools/reference/check_loo.md),
[`check_prior_sensitivity()`](https://www.gfrischkorn.org/bmmtools/reference/check_prior_sensitivity.md).

## Examples

``` r
if (FALSE) { # \dontrun{
check_pp(fit)
check_pp(fit, ndraws = 500, seed = 1)
} # }
```
