# Print and plot a design check

[`format()`](https://rdrr.io/r/base/format.html) returns the report of
[`design_check()`](https://www.gfrischkorn.org/bmmtools/reference/design_check.md)
as lines of text and [`print()`](https://rdrr.io/r/base/print.html)
prints them: the design, the values given and the link values used, then
per design the rates that answer the question, each with its Wilson 95 %
interval over the replications. The rates use converged fits only; the
first lines count the fits that converged, and a design without one
reads "no converged fit".
[summary()](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_recovery.md)
and
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
use every fit. Under bmm's default priors, the report names the prior on
each condition effect, which acts on the detection rate. No verdict is
printed:
[`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
gives one for a target you choose, and the closing lines show the call
for the true effects.

## Usage

``` r
# S3 method for class 'bmmtools_design_check'
format(x, ...)

# S3 method for class 'bmmtools_design_check'
print(x, ...)

# S3 method for class 'bmmtools_design_check'
plot(x, ...)
```

## Arguments

- x:

  A `bmmtools_design_check` object.

- ...:

  For [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
  arguments of
  [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  that replace the defaults. Unused by
  [`format()`](https://rdrr.io/r/base/format.html) and
  [`print()`](https://rdrr.io/r/base/print.html).

## Value

[`format()`](https://rdrr.io/r/base/format.html): a character vector,
one element per line. [`print()`](https://rdrr.io/r/base/print.html):
`x`, invisibly.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html): a ggplot
object.

## Details

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
with defaults read from the object: with conditions, the detection rate
of the effects; without, the correlation between true and estimated
subject values. The design variable with more values is the x axis
(`n_trials` on a tie) and the other the colour.

## Reading the report

- **Effects**: the share of replications whose interval for the effect
  excludes 0 (`detected`), the share whose estimate has the sign of the
  true effect, and the mean interval width on the link scale.

- **No true effect**: a parameter given the same value in every
  condition. Its effect is still estimated, and the share of intervals
  that exclude 0 is a false-positive rate.

- **Individual differences**: the correlation between true and estimated
  subject values, with its interval, and the reliability of the subject
  estimates.

- **Parameters**: bias, coverage and interval width of the population
  values.

## Examples

``` r
if (FALSE) { # \dontrun{
x <- design_check(...)
x
plot(x)
plot(x, metric = "sign_recovery")
} # }
```
