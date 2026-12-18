# Pareto k of PSIS-LOO for one fit

**\[experimental\]**

## Usage

``` r
check_loo(fit, ...)

# Default S3 method
check_loo(fit, ...)

# S3 method for class 'brmsfit'
check_loo(fit, ...)
```

## Arguments

- fit:

  A `brmsfit`, and so also a `bmmfit`.

- ...:

  Passed to methods.

## Value

A one-row tibble with `elpd`, `se_elpd`, `p_loo` and `looic` (loo's
estimates, named as in the apabayes `loo` contract), `n_obs` (the number
of observations), `ndraws` (the number of posterior draws),
`k_threshold`, `n_k_high` (the observations whose Pareto k exceeds
`k_threshold`), `share_k_high` (`n_k_high / n_obs`) and `max_k`.

## Details

Runs PSIS leave-one-out cross-validation on a fit with
[`brms::loo()`](https://mc-stan.org/loo/reference/loo.html) and reduces
the result to one row: loo's estimates and how many observations have a
Pareto k above loo's threshold.

The threshold is loo's own for the number of draws `S`,
`min(1 - 1 / log10(S), 0.7)`: 0.7 from about 2150 draws on and lower
with fewer (0.667 at 1000). Above it the importance-sampling estimate of
that observation's contribution is unreliable, which is what loo warns
about.

A model whose rows are subjects, one row of summary statistics per
subject, leaves out a subject and its random effect with each row, so
most of its k exceed the threshold however well it fits.

brms computes the log likelihood from the model's family when it is
asked for, so a fit made with one version of bmm and read with another
can fail here.

## See also

[`check_prior_sensitivity()`](https://www.gfrischkorn.org/bmmtools/reference/check_prior_sensitivity.md),
[`check_pp()`](https://www.gfrischkorn.org/bmmtools/reference/check_pp.md),
and
[`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md),
whose `posterior_checks` stage runs all three.

## Examples

``` r
if (FALSE) { # \dontrun{
fit <- bmm::bmm(bmm::bmf(kappa ~ 1, thetat ~ 1), data, model)
check_loo(fit)
} # }
```
