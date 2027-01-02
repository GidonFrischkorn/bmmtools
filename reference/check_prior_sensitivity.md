# Power-scaling prior sensitivity of one fit

**\[experimental\]**

## Usage

``` r
check_prior_sensitivity(fit, ...)

# Default S3 method
check_prior_sensitivity(fit, ...)

# S3 method for class 'brmsfit'
check_prior_sensitivity(fit, variables = NULL, ...)
```

## Arguments

- fit:

  A `brmsfit`, and so also a `bmmfit`.

- ...:

  Passed to methods.

- variables:

  The draws variables to check. `NULL`, the default, takes the
  population, SD and correlation parameters of a bmm fit whose draws
  vary; parameters fixed to a constant are left out. Named variables are
  kept even when constant, with `NA` sensitivities.

## Value

A tibble with one row per variable: `term`, `prior_sensitivity` and
`likelihood_sensitivity` (priorsense's cumulative Jensen-Shannon
distance gradients) and `diagnosis`, priorsense's text (`"-"` when it
flags nothing). The attribute `threshold` is priorsense's bar for its
diagnosis.

## Details

Measures how much the posterior of each parameter moves when the prior
or the likelihood is power-scaled, with
[`priorsense::powerscale_sensitivity()`](https://mc-stan.org/priorsense/reference/powerscale-sensitivity.html),
and returns priorsense's diagnosis per parameter.

priorsense diagnoses a potential prior-likelihood conflict when both
sensitivities reach its threshold, and a potentially strong prior with a
weak likelihood when only the prior sensitivity does. The threshold is
priorsense's default, recorded here and not chosen: in small designs the
sensitivities of a correctly specified model sit near it, so a flag is
something to look at, not a failure.

Power-scaling needs the log prior density of every draw, which brms
stores as `lprior` when the priors are proper, and the log likelihood,
which brms computes from the model's family.

The table has the shape of the apabayes `diagnostics` contract: `term`
and columns after it.

## See also

[`check_loo()`](https://www.gfrischkorn.org/bmmtools/reference/check_loo.md),
[`check_pp()`](https://www.gfrischkorn.org/bmmtools/reference/check_pp.md).

## Examples

``` r
if (FALSE) { # \dontrun{
check_prior_sensitivity(fit)
check_prior_sensitivity(fit, variables = "b_kappa_Intercept")
} # }
```
