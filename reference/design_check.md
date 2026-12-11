# Check whether a study design recovers the effects of interest

`design_check()` answers a question asked before data are collected:
with this many subjects, this many trials and these plausible parameter
values, how often does a bmm model find the effect, and how well does it
recover each person's parameters? It converts the values to the model's
link scale, builds the
[`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
call for the design, runs it into `dir` and returns the grid's result
with a record of what was asked.

## Usage

``` r
design_check(
  model,
  pars,
  n_subjects,
  n_trials,
  sds,
  dir,
  reps = 50,
  effect_sds = NULL,
  formula = NULL,
  prior = NULL,
  condition_col = "condition",
  trial_design = NULL,
  generator = NULL,
  seed = NULL,
  workers = NULL,
  ...,
  .fitter = NULL
)
```

## Arguments

- model:

  A bmm model object, such as `bmm::mixture2p(resp_error = "y")`. Its
  data are simulated as in
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md):
  by the model's adapter in bmmtools, else by bmm's `simulate_data()`
  where the installed bmm exports it with a method for the model, else
  by `generator`. A model none of these serves stops before `dir` is
  created.

- pars:

  The population values on the natural scale, under the model's
  parameter names. Without conditions, a named numeric vector with one
  value per estimated parameter: `c(kappa = 8, thetat = 0.75)`. With
  conditions, a named list whose elements are either one number (the
  same value in every condition) or a named numeric vector with one
  value per condition: `list(kappa = c(A = 8, B = 5), thetat = 0.75)`.
  Every vector carries the same condition names in the same order; the
  first condition is the reference. Condition names consist of letters
  and digits. A fixed parameter of the model cannot be given.

- n_subjects, n_trials:

  Positive whole numbers, one or several without duplicates. Every
  number of subjects is crossed with every number of trials, and each
  pair is one design. `n_trials` is the number of trials per subject in
  each condition.

- sds:

  A named numeric vector with one entry per parameter in `pars`: the
  standard deviation of subjects around the population value on the link
  scale, in the reference condition. `0` means no individual differences
  in that parameter.

- dir:

  The directory the fits and their results are stored in, created if
  needed. A second call with the same arguments fits nothing, and a call
  with more `reps` fits only the new replications. Use a new directory
  for other values:
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  stops when the values differ from those stored.

- reps:

  The number of simulated data sets per design.

- effect_sds:

  Needed when `pars` has conditions, and `NULL` otherwise: a named
  numeric vector with, for every parameter whose `sds` entry is above 0,
  the standard deviation across subjects of the condition effect on the
  link scale, independent of the subject's level in the reference
  condition. With more than two conditions it applies to every
  non-reference condition. It must be above 0 for a parameter that
  varies between subjects; a parameter with an SD of 0 takes none.

- formula, prior:

  The fit's formula and priors, passed to
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md).
  `NULL` uses the formula the grid writes for the design, with a
  condition effect and a subject-varying condition effect on every
  parameter, and bmm's default priors.

- condition_col:

  The name of the condition column in the simulated data and in the
  effect terms (`kappa_condition1`): letters and digits, starting with a
  letter.

- trial_design, generator:

  Passed to
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md).

- seed:

  `NULL` or a single number, passed to
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md).
  A number leaves the session's random number state as it was; `NULL`
  draws from it.

- workers:

  `NULL`, a whole number of local R workers, or `"plan"`, passed to
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md);
  with workers, `seed` must be a single number.

- ...:

  Passed to the fitter, such as `chains`, `iter`, `cores` and `backend`,
  as in
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md).
  The arguments of
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  that `design_check()` sets itself cannot be given here.

- .fitter:

  For tests: a function used instead of
  [`bmm::bmm()`](https://venpopov.com/bmm/reference/bmm.html).

## Value

The
[`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
result, a `bmmtools_recovery` tibble with the added class
`bmmtools_design_check` and an attribute `design_check`: a list with the
values as given (`pars`, `sds`, `effect_sds`, `n_subjects`, `n_trials`,
`reps`, `seed`), the conversion (`link_pars`, a data frame with
`parameter`, `condition`, `link`, `natural` and `link_value`), the
`conditions` and `condition_col` (`NULL` without conditions), the
`model`'s classes and bmm version, the source of the priors
(`"bmm default"` or `"user"`), `effect_priors` (under bmm's defaults,
the prior on each parameter's condition effect, named by parameter;
`NULL` otherwise), the kind of fit (`"sampling"`), and `grid_args`, the
arguments of the
[`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
call apart from `model` and `dir`.
[summary()](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_recovery.md),
[`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
and
[`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
work on the result as on any grid.

## Conditions

A condition is a within-subject factor: every subject does every
condition. The effect of a condition is the difference of its link value
from the reference condition's, a treatment contrast, and is scored on
the link scale under the term `<parameter>_<condition_col><j>` for the
(j + 1)th condition. A parameter given one value has a true effect of 0
that is still estimated: for it, the share of intervals that exclude 0
is a false-positive rate.

A subject's link value in the reference condition has the SD given in
`sds`; in every other condition it is the reference value plus an effect
with the SD given in `effect_sds`, drawn independently. The default fit
formula, `(1 + condition || id)`, assumes the same.

For the weights of a `softmax` link (`thetat` and `thetant` of
`mixture3p`), the values are probabilities that sum to less than 1 in
every condition, and they are converted together: a change in one weight
changes the link value of every weight in the group.

## Run time

Every replication of every design is a full Bayesian fit. Before
fitting, a message gives the number of fits; after the first
replication, another gives the time it took and an estimate for the
rest. Fits already stored in `dir` for the same call are read, not
refitted. Both have the class `bmmtools_design_check_message` and can be
silenced with
`suppressMessages(classes = "bmmtools_design_check_message")`.

## See also

[`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
for designs this function does not cover,
[`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
to read off the smallest design that meets a target.

## Examples

``` r
if (FALSE) { # \dontrun{
x <- design_check(
  bmm::mixture2p(resp_error = "y"),
  pars = list(kappa = c(A = 8, B = 5), thetat = 0.75),
  n_subjects = c(30, 60), n_trials = 100,
  sds = c(kappa = 0.3, thetat = 0.5),
  effect_sds = c(kappa = 0.15, thetat = 0.2),
  dir = "design-check", seed = 1
)
# the detection target applies to the effect row of the true effect
# only: for thetat_condition1, whose true value is 0, detection is a
# false positive, and the effect's sd row is a different quantity. Only
# converged fits count, as in the printed rates.
kappa_effect <- x$level == "effect" & x$term == "kappa_condition1"
smallest_design(x[kappa_effect & x$converged %in% TRUE, ],
  target = c(detected = 0.8), along = "n_subjects", by = NULL
)
} # }
```
