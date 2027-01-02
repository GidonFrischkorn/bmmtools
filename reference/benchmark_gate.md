# Judge the current code against the published one

**\[experimental\]**

## Usage

``` r
benchmark_gate(x, bar = 1.2, metric = "us_per_gradient", ci_level = 0.95)
```

## Arguments

- x:

  A
  [`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
  result run with a `reference`.

- bar:

  How much worse the current code may be: a cost may be at most `bar`
  times the reference's, a rate at least `1 / bar` times.

- metric:

  The column judged: `"us_per_gradient"`, the cost per gradient, by
  default, or another time or cost column of `x` measured per round (not
  `compile_seconds`), or one of the four ESS rates. A cost passes when
  the ratio is at most `bar`. A rate passes when the ratio is at least
  `1 / bar`. An ESS rate varies far more between runs than the cost per
  gradient, through the sampler's own Monte Carlo error, and needs many
  more runs to be judged.

- ci_level:

  The level of the ratio's interval.

## Value

A tibble, one row per thread count: `threads`, `metric`, `ratio`
(current over reference, the geometric mean of the per-round ratios),
`ci_low`, `ci_high`, `n_pairs`, `ci_method`, `sigma_log` (the standard
deviation of the log ratios, `NA` below two pairs), `p_pass_unchanged`,
`bar`, `pass` (`ratio <= bar` for a cost, `ratio >= 1 / bar` for a rate)
and `note`, which for a rate says that it was judged at or above
`1 / bar`.

## Details

One row per thread count: the ratio of the current code's cost or rate
over the published reference's, fitted side by side in one
[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
call, and whether it stays within `bar`.

The ratio is taken within each round, between implementations fitted on
the same machine in rotated order, so it does not depend on the machine
the reference was published from.

`p_pass_unchanged` is `pnorm(log(bar) / (sigma_log / sqrt(n_pairs)))`:
the probability that an unchanged model passes, given the spread this
call measured between its own rounds, for a cost and for a rate alike.
It is `NA` with one pair, and at a `bar` of 1 with no spread. It says
what the run's own spread allows, so every gate result states how likely
it was to pass had nothing changed. Below 0.99 a warning says the run is
too noisy to judge; more `runs` narrow it.

Without a reference, `pass` is `NA` and `note` says so: the first
published record becomes the reference. `note` also names runs that did
not converge, a threaded implementation whose likelihood is one chunk,
and a reference whose program declares another number of parameters.

## See also

[`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)

## Examples

``` r
if (FALSE) { # \dontrun{
benchmark_gate(benchmark_model(plan, reference = published))
} # }
```
