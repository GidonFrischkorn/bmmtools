## Checks at a glance

Every data set here was simulated from known values. The card shows
whether the model returns them, not whether it describes people.

### Count for the verdict (4)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDdsMTAgMTBNMTcgN0w3IDE3IiAvPjwvc3ZnPg==)Is
the stated uncertainty right?Simulation-based calibrationNot
passed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Parameters outside the expected rangekappa, between-subject SD | 1 of 4 | none | Not passed |
| Fits with a failed convergence check0 of 100 fits flagged; the criterion allows up to 0.05 (5 of 100) | 0% | at most 5% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- no ranked variable outside SBC's 95% simultaneous ECDF bandvalue 1;
  not met; sd_id\_\_kappa_Intercept
- at most a share of 0.05 of the fits with a failed check (Rhat above
  1.05, rank ESS ratio below 0.5, or missing diagnostics, from SBC's
  Rhat and ESS of each fit's draws taken as one chain); the value is the
  share of fits flagged, and a fit that fails two checks counts
  oncevalue 0; met; 0 of 100 fits flagged; the criterion allows up to
  0.05 (5 of 100)

#### Where the true values fall among the estimates

If the stated uncertainty is right, the line stays inside the shaded
range. A line that leaves it at the top means the model tends to
estimate too high; at the bottom, too low; at both, that the intervals
are too narrow or too wide.

##### kappa, between-subject SD leaves the range

##### kappa, population mean inside the range

##### thetat, population mean inside the range

##### thetat, between-subject SD inside the range

The plan's design and sampler for this check: 20 subjects, 50 trials,
100 simulated data sets, 2 chains, 500 iterations, seed 2605.

It runs under [a prior of its own](#how-prior).

The criterion lets a share of the calibration's fits fail a convergence
check (an Rhat or rank ESS past its bar, or a missing diagnostic); a fit
that fails two checks counts once. The plan does not set this share; it
is the default of bmmtools 0.3.1.9000.

The per-fit checks read SBC's statistics, which join a fit's chains into
one sequence; chains that settle in different places can pass them.

Fits
:   100

Fits with a high Rhat
:   0

Fits with a low rank ESS
:   0

Fits with a missing diagnostic
:   0

| Parameter                                            | Expected range |
|------------------------------------------------------|----------------|
| kappa, population mean `b_kappa_Intercept`           | inside         |
| thetat, population mean `b_thetat_Intercept`         | inside         |
| kappa, between-subject SD `sd_id__kappa_Intercept`   | leaves it      |
| thetat, between-subject SD `sd_id__thetat_Intercept` | inside         |

Simulation-based calibration, by parameter {.data}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Fits `n_fits`
:   fits of the calibration

Fits with a high Rhat `n_high_rhat`
:   from SBC's statistics

Fits with a low rank ESS `n_low_ess_to_rank`
:   from SBC's statistics

Fits with a missing diagnostic `n_missing`
:   from SBC's statistics

Expected range `outside_band`
:   whether the calibration's curve leaves it

Stage “Implementation (SBC)” of the run, ran in 752 seconds, read from
an earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the fits return the true values?Parameter
recoveryPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Intervals that contain the true value: population means | 96.7% | not reliably below 95% | Passed |
| Intervals that contain the true value: between-subject SDs | 93.3% | not reliably below 95% | Passed |
| Largest average error, in posterior SDs (100 trials and more) | 0.14 | at most 0.5 | Passed |
| Intervals that contain the true value: individual subjects | 93.1% | at least 90% | Passed |
| Simulated data sets per design | 10 | at least 10 | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- 95% interval coverage of every population parameter, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of parametersvalue 0.967; met
- 95% interval coverage of every between-subject SD, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of SDsvalue 0.933; met
- mean z-score within +/-0.5 for every population parameter over the
  fits at 100 trials and abovevalue 0.14; met
- subject-level 95% interval coverage of at least 0.9 for every
  subject-varying parameter, the mean over all fits of each fit's
  sharevalue 0.931; met
- at least 10 replications per designvalue 10; met

| Kind of estimate    | Parameter | Mean z         |
|---------------------|-----------|----------------|
| Population means    | kappa     | 0.0525 (0.173) |
| Population means    | thetat    | -0.14 (0.125)  |
| Between-subject SDs | kappa     | 0.095 (0.151)  |
| Between-subject SDs | thetat    | -0.0383 (0.17) |

Parameter recovery, designs from 100 trials, by kind of estimate and
parameter. Values in brackets are Monte Carlo standard errors. {.data}

| Parameter | 95% coverage    |
|-----------|-----------------|
| kappa     | 0.931 (0.00784) |
| thetat    | 0.938 (0.00659) |

Parameter recovery, all designs, individual subjects, by parameter.
Values in brackets are Monte Carlo standard errors. {.data}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Mean z `z_mean`
:   average error in units of the posterior SD

95% coverage `coverage`
:   share of 95% intervals that contain the true value

The numbers of each design are under [How the results change with the
design](#change).

Stage “Recovery” of the run, ran in 7330 seconds, read from an earlier
run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Does
the sampler work
reliably?ComputationPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Fits within the Rhat and divergence limits (100 trials and more)40 of 40 fits at 100 trials and above pass; 1 of them has a low effective sample size, reported, not judged | 100% | at least 95% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- at least 0.95 of the recovery fits at 100 trials and above have a
  largest Rhat of at most 1.05 and at most 10 divergent transitions; the
  effective sample size is reported, not judgedvalue 1; met; 40 of 40
  fits at 100 trials and above pass; 1 of them has a low effective
  sample size, reported, not judged

Computation, all designs. Values in brackets are Monte Carlo standard
errors.

Fits
:   60

Passed all checks
:   58

Pass rate
:   0.967 (0.0277)

Largest Rhat
:   1.03

Smallest bulk ESS
:   222

Smallest tail ESS
:   312

Divergences
:   0

Seconds per fit
:   90

Failed
:   0

Low ESS only
:   2

Computation, designs from 100 trials. Values in brackets are Monte Carlo
standard errors.

Failed
:   0

Low ESS only
:   1

Fits
:   40

Share within limits
:   1 (0.0241)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Fits `n_cells`
:   number of fits

Passed all checks `n_converged`
:   fits that passed every convergence check

Pass rate `pass_rate`
:   share of fits that passed every convergence check

Largest Rhat `max_rhat`
:   over the fits of the design

Smallest bulk ESS `min_ess_bulk`
:   effective sample size

Smallest tail ESS `min_ess_tail`
:   effective sample size

Divergences `n_divergent`
:   divergent transitions

Seconds per fit `median_fit_seconds`
:   median

Failed `n_failed_rhat_divergent`
:   fits over the Rhat or divergence limit, and data sets without a fit

Low ESS only `n_low_ess_only`
:   fits whose only problem is a low effective sample size

Share within limits `rate_rhat_divergent`
:   share of fits within the Rhat and divergence limits

The numbers of each design are under [Does the sampler work
reliably?](#sampler).

Stage “Computation” of the run, ran in 0.00894 seconds, read from an
earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Are
correlations between parameters recovered?Individual
differencesPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Intervals that contain the true value: correlations | 96.7% | not reliably below 95% | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- 95% interval coverage of every generating correlation, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of correlationsvalue 0.967; met

The numbers of each design are under [More results](#more).

Stage “Individual differences” of the run, ran in 0.00991 seconds, read
from an earlier run.

### Reported, do not change the verdict (4)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the priors produce plausible data?Prior predictive
checkPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Simulated data at the floor or ceiling of the scale | 0% | at most 10% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- largest floor or ceiling rate of the prior predictive draws under the
  calibration's prior at most 0.1value 0; met

The plan's design and sampler for this check: 20 subjects, 50 trials,
500 draws, 2 chains, 1000 iterations, seed 2604.

The verdict is judged on the draws under the [calibration's
prior](#how-prior); the draws under bmm's default priors are reported,
not judged.

| Prior | At the floor | At the ceiling | Median | Upper tenth | Upper twentieth |
|----|----|----|----|----|----|
| bmm's default priors | 0 (0.00199) | 0 (0.00199) | 0.000529 | 1.98 | 2.56 |
| the calibration's prior | 0 (0.00199) | 0 (0.00199) | 0.000757 | 1.89 | 2.52 |

Prior predictive check, y, by prior. Values in brackets are Monte Carlo
standard errors. {.data}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

At the floor `floor_rate`
:   share of simulated data at the lower limit

At the ceiling `ceiling_rate`
:   share of simulated data at the upper limit

Median `q50`
:   of the simulated data

Upper tenth `q90`
:   value that a tenth of the simulated data exceed

Upper twentieth `q95`
:   value that a twentieth of the simulated data exceed

Reported without counting for the verdict, by default.

Stage “Prior predictive” of the run, ran in 39 seconds, read from an
earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the data determine the
parameters?IdentifiabilityPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| How much the data narrow the prior (largest design, 50 × 300) | 0.998 | above 0 | Passed |
| Largest average error, in posterior SDs (largest design, 50 × 300) | 0.474 | at most 2 | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- contraction above 0 for every population parameter at the largest
  design (50 x 300)value 0.998; met
- mean z-score within +/-2 for every population parameter at the largest
  design (50 x 300)value 0.474; met

The numbers of each design are under [More results](#more).

Reported without counting for the verdict, by default.

Stage “Identifiability” of the run, ran in 0.0929 seconds, read from an
earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDEyaDEwIiAvPjwvc3ZnPg==)How
many trials does a study need?Data requirements300
trials![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Trials per person from which the lower limit of r is at least 0.8 (50 subjects) | 300 | reached in the grid | Passed |
| Intervals that contain the true value: population means | 96.7% | not reliably below 95% | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- the smallest number of trials at which every subject-varying parameter
  has person-level r_low \>= 0.8 at 50 subjects (0.8 is a convention,
  not a finding)value 300; met
- 95% interval coverage of every population parameter, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of parameters (the recovery stage's test)value 0.967;
  met

The read-off at a lower limit of 0.8 is a convention, not a finding; the
other columns show how the answer moves with the bar. The row “all” is
the largest read-off over the parameters, and a dash means the grid does
not reach the bar.

| Parameter | Trials for r of 0.7 | Trials for r of 0.8 | Trials for r of 0.9 |
|-----------|---------------------|---------------------|---------------------|
| kappa     | 100                 | 300                 | 300                 |
| thetat    | 100                 | 100                 | 300                 |
| all       | 100                 | 300                 | 300                 |

Data requirements, 50 subjects, individual subjects, by parameter
{.data}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Trials for r of 0.7 `n_trials_at_r_low_0.7`
:   smallest number from which the lower limit of r is at least 0.7

Trials for r of 0.8 `n_trials_at_r_low_0.8`
:   smallest number from which the lower limit of r is at least 0.8

Trials for r of 0.9 `n_trials_at_r_low_0.9`
:   smallest number from which the lower limit of r is at least 0.9

Reported without counting for the verdict, by default.

Stage “Data requirements” of the run, ran in 0.102 seconds, read from an
earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDEyaDEwIiAvPjwvc3ZnPg==)Does
it agree with another
implementation?AgreementReported![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion                             | Result | Needed               | Verdict  |
|---------------------------------------|--------|----------------------|----------|
| Largest difference from the reference | 0.0172 | reported, not judged | Reported |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- reported, not judged: largest absolute difference from the
  referencevalue 0.0172; not judged

The estimates are compared with a reference implementation: mixtur 1.2.3
(source: mixtur), run as
`fit_mixtur(model = '2_component', unit = 'radians') per subject; link-scale mean; 2000 subject resamples, seed 2606`,
dated 2026-10-28.

The fit compared is the first fitted replication of the largest design:
replication 1 of the 50 × 300 design (50 subjects, 300 trials).

| Parameter | Estimate | Reference | Difference | Interval contains it |
|-----------|----------|-----------|------------|----------------------|
| kappa     | 7.89     | 7.91      | -0.0172    | yes                  |
| thetat    | 0.737    | 0.741     | -0.00334   | yes                  |

Agreement, 50 × 300, population means, by parameter {.data}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Estimate `estimate`
:   of the fit compared

Reference `reference`
:   the other implementation's estimate

Difference `bias`
:   estimate minus reference

Interval contains it `covered`
:   whether the fit's interval contains the reference

Stage “Agreement” of the run, ran in 0.977 seconds, read from an earlier
run.

### Not run or not applicable (2)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDEyaDEwIiAvPjwvc3ZnPg==)Can
it be told apart from other models?Model recoveryNot
run![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

**Not built**: not run (#6)

Criterion: not defined yet.

Stage “Model recovery” of the run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDEyaDEwIiAvPjwvc3ZnPg==)Do
single fits pass further model checks?Posterior checksNot
run![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

**Not run**: the run by bmmtools 0.3.0 had no such stage

Criterion: reported, not judged: largest share of observations with
Pareto k above loo's threshold; number of parameters priorsense flags,
counted once per design (prior sensitivity at least its threshold of
0.05); smallest posterior predictive p-value from bmm::ppp().

Stage “Posterior checks” of the run.

## Results by design

A design is written as subjects × trials per person. The filter applies
to all results in this part.

The charts of this card are drawn by a script, which does not run here.
The tables hold the same numbers; of the calibration's curves the card
says whether they stay in their range.

### What went in, what came back

Each line is one simulated data set: the estimate as a dot with its 95%
interval, sorted by estimate within a design. About 95 of 100 intervals
should contain the true value.

true valueinterval contains itinterval misses it, marked ×

**Population means**

#### kappa true value 8, contained in 59 of 60 intervals (all designs)

#### thetat true value 0.75, contained in 58 of 60 intervals (all designs)

**Between-subject SDs**

#### kappa true value 0.3, contained in 56 of 60 intervals (all designs)

#### thetat true value 0.5, contained in 57 of 60 intervals (all designs)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Every estimate and its interval (120 rows)

| Design | Data set | kappa | thetat |
|----|----|----|----|
| 20 × 30 | 1 | 7.72 (5.75 to 10.3) | 0.79 (0.728 to 0.852) |
| 20 × 30 | 2 | 7.54 (6.1 to 9.35) | 0.757 (0.689 to 0.823) |
| 20 × 30 | 3 | 8.13 (6.44 to 10.2) | 0.748 (0.662 to 0.824) |
| 20 × 30 | 4 | 10.2 (7.48 to 14.3) | 0.717 (0.653 to 0.782) |
| 20 × 30 | 5 | 7.1 (5.43 to 9.35) | 0.778 (0.71 to 0.839) |
| 20 × 30 | 6 | 7.08 (5.8 to 8.57) | 0.767 (0.675 to 0.849) |
| 20 × 30 | 7 | 7.73 (6.08 to 9.72) | 0.766 (0.709 to 0.82) |
| 20 × 30 | 8 | 7.48 (5.79 to 9.43) | 0.731 (0.663 to 0.793) |
| 20 × 30 | 9 | 9.07 (6.44 to 12.4) | 0.712 (0.653 to 0.769) |
| 20 × 30 | 10 | 9.33 (7.78 to 11.3) | 0.739 (0.673 to 0.799) |
| 50 × 30 | 1 | 7.76 (6.68 to 9.12) | 0.81 (0.769 to 0.854) **misses** |
| 50 × 30 | 2 | 7.07 (6.18 to 8.18) | 0.731 (0.679 to 0.778) |
| 50 × 30 | 3 | 8.22 (7.13 to 9.39) | 0.736 (0.689 to 0.781) |
| 50 × 30 | 4 | 7.45 (6.58 to 8.45) | 0.743 (0.708 to 0.777) |
| 50 × 30 | 5 | 8.04 (6.92 to 9.25) | 0.76 (0.72 to 0.801) |
| 50 × 30 | 6 | 8.7 (7.29 to 10.4) | 0.744 (0.706 to 0.783) |
| 50 × 30 | 7 | 8.9 (7.56 to 10.4) | 0.745 (0.706 to 0.784) |
| 50 × 30 | 8 | 8.04 (6.93 to 9.31) | 0.76 (0.712 to 0.805) |
| 50 × 30 | 9 | 8.55 (7.29 to 9.99) | 0.713 (0.678 to 0.748) **misses** |
| 50 × 30 | 10 | 7.08 (6.16 to 8.12) | 0.751 (0.716 to 0.785) |
| 20 × 100 | 1 | 8.4 (7.18 to 9.76) | 0.755 (0.712 to 0.793) |
| 20 × 100 | 2 | 8.22 (6.75 to 9.94) | 0.778 (0.72 to 0.829) |
| 20 × 100 | 3 | 7.78 (6.49 to 9.49) | 0.724 (0.679 to 0.765) |
| 20 × 100 | 4 | 9.46 (7.49 to 11.9) | 0.773 (0.703 to 0.838) |
| 20 × 100 | 5 | 8.35 (7.42 to 9.33) | 0.739 (0.667 to 0.8) |
| 20 × 100 | 6 | 9.39 (8.35 to 10.7) **misses** | 0.755 (0.703 to 0.801) |
| 20 × 100 | 7 | 8.88 (7.49 to 10.6) | 0.755 (0.701 to 0.801) |
| 20 × 100 | 8 | 7.25 (6.13 to 8.64) | 0.73 (0.66 to 0.788) |
| 20 × 100 | 9 | 8.91 (7.79 to 10.1) | 0.735 (0.692 to 0.773) |
| 20 × 100 | 10 | 7.27 (6.19 to 8.45) | 0.756 (0.721 to 0.788) |
| 50 × 100 | 1 | 8.73 (7.89 to 9.67) | 0.724 (0.689 to 0.755) |
| 50 × 100 | 2 | 8.65 (7.74 to 9.61) | 0.756 (0.724 to 0.786) |
| 50 × 100 | 3 | 8.26 (7.4 to 9.13) | 0.739 (0.702 to 0.773) |
| 50 × 100 | 4 | 8.25 (7.45 to 9.12) | 0.735 (0.701 to 0.769) |
| 50 × 100 | 5 | 7.37 (6.64 to 8.22) | 0.728 (0.698 to 0.757) |
| 50 × 100 | 6 | 8.02 (7.18 to 8.88) | 0.769 (0.732 to 0.805) |
| 50 × 100 | 7 | 8.33 (7.57 to 9.17) | 0.738 (0.705 to 0.769) |
| 50 × 100 | 8 | 8.39 (7.45 to 9.45) | 0.77 (0.737 to 0.801) |
| 50 × 100 | 9 | 8.22 (7.42 to 9.12) | 0.729 (0.69 to 0.765) |
| 50 × 100 | 10 | 8.6 (7.57 to 9.82) | 0.738 (0.699 to 0.776) |
| 20 × 300 | 1 | 7.38 (6.26 to 8.74) | 0.757 (0.701 to 0.806) |
| 20 × 300 | 2 | 7.36 (6.11 to 8.88) | 0.739 (0.685 to 0.786) |
| 20 × 300 | 3 | 8.14 (7.01 to 9.46) | 0.735 (0.691 to 0.779) |
| 20 × 300 | 4 | 8.84 (7.5 to 10.3) | 0.747 (0.702 to 0.786) |
| 20 × 300 | 5 | 7.15 (6.22 to 8.17) | 0.772 (0.718 to 0.819) |
| 20 × 300 | 6 | 7.27 (5.92 to 8.81) | 0.752 (0.712 to 0.789) |
| 20 × 300 | 7 | 7.86 (6.73 to 9.1) | 0.783 (0.728 to 0.827) |
| 20 × 300 | 8 | 7.91 (6.28 to 9.89) | 0.722 (0.68 to 0.761) |
| 20 × 300 | 9 | 7.46 (6.47 to 8.56) | 0.751 (0.703 to 0.794) |
| 20 × 300 | 10 | 7.55 (6.55 to 8.72) | 0.757 (0.711 to 0.8) |
| 50 × 300 | 1 | 7.89 (7.25 to 8.58) | 0.737 (0.709 to 0.765) |
| 50 × 300 | 2 | 7.53 (6.87 to 8.25) | 0.746 (0.72 to 0.771) |
| 50 × 300 | 3 | 8.57 (7.88 to 9.32) | 0.752 (0.721 to 0.782) |
| 50 × 300 | 4 | 7.54 (6.87 to 8.25) | 0.764 (0.739 to 0.787) |
| 50 × 300 | 5 | 8.07 (7.39 to 8.87) | 0.749 (0.718 to 0.778) |
| 50 × 300 | 6 | 7.37 (6.7 to 8.1) | 0.742 (0.716 to 0.767) |
| 50 × 300 | 7 | 8 (7.31 to 8.76) | 0.742 (0.718 to 0.765) |
| 50 × 300 | 8 | 7.69 (6.96 to 8.51) | 0.759 (0.729 to 0.786) |
| 50 × 300 | 9 | 8.04 (7.29 to 8.9) | 0.76 (0.734 to 0.784) |
| 50 × 300 | 10 | 7.47 (6.76 to 8.24) | 0.737 (0.713 to 0.76) |

Every estimate and its interval, population means {.data filter=""}

| Design | Data set | kappa | thetat |
|----|----|----|----|
| 20 × 30 | 1 | 0.5 (0.239 to 0.846) | 0.438 (0.0305 to 0.983) |
| 20 × 30 | 2 | 0.196 (0.00951 to 0.529) | 0.513 (0.0496 to 1.04) |
| 20 × 30 | 3 | 0.186 (0.00868 to 0.479) | 0.663 (0.245 to 1.18) |
| 20 × 30 | 4 | 0.56 (0.261 to 0.939) | 0.36 (0.0192 to 0.826) |
| 20 × 30 | 5 | 0.449 (0.174 to 0.769) | 0.472 (0.0543 to 0.988) |
| 20 × 30 | 6 | 0.123 (0.00515 to 0.395) | 0.845 (0.466 to 1.48) |
| 20 × 30 | 7 | 0.285 (0.0182 to 0.628) | 0.308 (0.0203 to 0.763) |
| 20 × 30 | 8 | 0.207 (0.00719 to 0.618) | 0.405 (0.0366 to 0.887) |
| 20 × 30 | 9 | 0.56 (0.304 to 0.907) **misses** | 0.258 (0.0114 to 0.678) |
| 20 × 30 | 10 | 0.0976 (0.00403 to 0.344) | 0.48 (0.0686 to 0.917) |
| 50 × 30 | 1 | 0.353 (0.172 to 0.531) | 0.66 (0.364 to 0.993) |
| 50 × 30 | 2 | 0.151 (0.0103 to 0.357) | 0.678 (0.437 to 0.96) |
| 50 × 30 | 3 | 0.215 (0.0179 to 0.419) | 0.61 (0.385 to 0.912) |
| 50 × 30 | 4 | 0.161 (0.00901 to 0.343) | 0.251 (0.0143 to 0.54) |
| 50 × 30 | 5 | 0.273 (0.0431 to 0.484) | 0.491 (0.219 to 0.776) |
| 50 × 30 | 6 | 0.415 (0.229 to 0.624) | 0.421 (0.0562 to 0.702) |
| 50 × 30 | 7 | 0.354 (0.197 to 0.528) | 0.467 (0.234 to 0.722) |
| 50 × 30 | 8 | 0.319 (0.135 to 0.498) | 0.709 (0.472 to 0.998) |
| 50 × 30 | 9 | 0.342 (0.17 to 0.535) | 0.241 (0.0143 to 0.505) |
| 50 × 30 | 10 | 0.234 (0.0165 to 0.47) | 0.241 (0.0126 to 0.56) |
| 20 × 100 | 1 | 0.239 (0.0966 to 0.43) | 0.355 (0.178 to 0.616) |
| 20 × 100 | 2 | 0.361 (0.228 to 0.572) | 0.59 (0.369 to 0.937) |
| 20 × 100 | 3 | 0.344 (0.189 to 0.562) | 0.34 (0.14 to 0.589) |
| 20 × 100 | 4 | 0.448 (0.3003 to 0.703) **misses** | 0.758 (0.505 to 1.2) **misses** |
| 20 × 100 | 5 | 0.0944 (0.00387 to 0.273) **misses** | 0.67 (0.439 to 1.03) |
| 20 × 100 | 6 | 0.153 (0.0123 to 0.335) | 0.485 (0.293 to 0.757) |
| 20 × 100 | 7 | 0.292 (0.154 to 0.483) | 0.497 (0.292 to 0.792) |
| 20 × 100 | 8 | 0.282 (0.153 to 0.467) | 0.621 (0.408 to 0.96) |
| 20 × 100 | 9 | 0.173 (0.0234 to 0.338) | 0.335 (0.139 to 0.593) |
| 20 × 100 | 10 | 0.247 (0.0931 to 0.434) | 0.234 (0.0196 to 0.499) **misses** |
| 50 × 100 | 1 | 0.269 (0.177 to 0.368) | 0.492 (0.369 to 0.65) |
| 50 × 100 | 2 | 0.31 (0.219 to 0.431) | 0.52 (0.386 to 0.696) |
| 50 × 100 | 3 | 0.296 (0.198 to 0.414) | 0.568 (0.438 to 0.744) |
| 50 × 100 | 4 | 0.259 (0.169 to 0.367) | 0.543 (0.405 to 0.713) |
| 50 × 100 | 5 | 0.293 (0.204 to 0.406) | 0.429 (0.303 to 0.586) |
| 50 × 100 | 6 | 0.315 (0.233 to 0.424) | 0.671 (0.52 to 0.869) **misses** |
| 50 × 100 | 7 | 0.238 (0.143 to 0.344) | 0.499 (0.372 to 0.68) |
| 50 × 100 | 8 | 0.359 (0.269 to 0.476) | 0.532 (0.396 to 0.728) |
| 50 × 100 | 9 | 0.278 (0.188 to 0.392) | 0.587 (0.46 to 0.759) |
| 50 × 100 | 10 | 0.381 (0.289 to 0.503) | 0.635 (0.488 to 0.821) |
| 20 × 300 | 1 | 0.339 (0.241 to 0.511) | 0.571 (0.4 to 0.861) |
| 20 × 300 | 2 | 0.4 (0.283 to 0.586) | 0.536 (0.37 to 0.81) |
| 20 × 300 | 3 | 0.311 (0.212 to 0.472) | 0.45 (0.312 to 0.687) |
| 20 × 300 | 4 | 0.312 (0.216 to 0.48) | 0.45 (0.312 to 0.673) |
| 20 × 300 | 5 | 0.265 (0.163 to 0.421) | 0.618 (0.432 to 0.918) |
| 20 × 300 | 6 | 0.398 (0.289 to 0.583) | 0.427 (0.3 to 0.633) |
| 20 × 300 | 7 | 0.3 (0.206 to 0.447) | 0.611 (0.43 to 0.885) |
| 20 × 300 | 8 | 0.504 (0.365 to 0.739) **misses** | 0.386 (0.256 to 0.585) |
| 20 × 300 | 9 | 0.283 (0.189 to 0.426) | 0.502 (0.352 to 0.76) |
| 20 × 300 | 10 | 0.295 (0.198 to 0.448) | 0.489 (0.334 to 0.76) |
| 50 × 300 | 1 | 0.286 (0.225 to 0.366) | 0.484 (0.383 to 0.612) |
| 50 × 300 | 2 | 0.299 (0.234 to 0.38) | 0.44 (0.348 to 0.564) |
| 50 × 300 | 3 | 0.273 (0.212 to 0.351) | 0.55 (0.438 to 0.705) |
| 50 × 300 | 4 | 0.306 (0.243 to 0.392) | 0.424 (0.33 to 0.554) |
| 50 × 300 | 5 | 0.293 (0.232 to 0.373) | 0.549 (0.447 to 0.694) |
| 50 × 300 | 6 | 0.322 (0.259 to 0.409) | 0.43 (0.334 to 0.552) |
| 50 × 300 | 7 | 0.286 (0.226 to 0.368) | 0.4 (0.312 to 0.512) |
| 50 × 300 | 8 | 0.335 (0.267 to 0.426) | 0.503 (0.403 to 0.641) |
| 50 × 300 | 9 | 0.327 (0.258 to 0.413) | 0.439 (0.345 to 0.57) |
| 50 × 300 | 10 | 0.326 (0.258 to 0.417) | 0.39 (0.303 to 0.506) |

Every estimate and its interval, between-subject SDs {.data filter=""}

### Can I measure individual people?

Correlation of estimated with true values in a typical single study.
Labels: good from 0.9, adequate from 0.8, limited from 0.7.

|  | 20 × 30 | 50 × 30 | 20 × 100 | 50 × 100 | 20 × 300 | 50 × 300 |
|----|----|----|----|----|----|----|
| kappa | **0.619**not recommended | **0.544**not recommended | **0.769**limited | **0.778**limited | **0.933**good | **0.919**good |
| thetat | **0.587**not recommended | **0.675**not recommended | **0.852**adequate | **0.857**adequate | **0.917**good | **0.942**good |

Median correlation, by parameter and design {.matrix filter=""}

The labels hold for the between-subject SDs this plan simulates on the
link scale (kappa 0.3, thetat 0.5); a population that differs less
between subjects is measured less well by the same design. They are
reported and do not count for the verdict.

### Can I detect correlations between parameters?

Share of 10 simulated studies whose interval excludes zero. For a true
correlation of zero this is the false-positive rate, which should be
low. The shares are reported and do not count for the verdict.

|  | 20 × 30 | 50 × 30 | 20 × 100 | 50 × 100 | 20 × 300 | 50 × 300 |
|----|----|----|----|----|----|----|
| kappa – thetat | **0%**false positives | **10%**false positives | **0%**false positives | **0%**false positives | **0%**false positives | **10%**false positives |

Detection rate, by pair of parameters and design {.matrix filter=""}

### How the results change with the design

Each point summarises the data sets of one design.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Recovery by design (36 rows)

| Design | Estimate | Parameter | Data sets | Bias | Error (RMSE) | 95% coverage | Coverage, half | Interval width | r | r, lower limit | r, upper limit | Median r |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | Population means | kappa | 10 | 0.14 (0.331) | 1 | 1 (0.0874) | 0.5 (0.158) | 4.19 | – | – | – | – |
| 20 × 30 | Population means | thetat | 10 | 0.000582 (0.00816) | 0.0245 | 1 (0.0874) | 0.6 (0.156) | 0.134 | – | – | – | – |
| 20 × 30 | Between-subject SDs | kappa | 10 | 0.0164 (0.0576) | 0.174 | 0.9 (0.118) | 0.2 (0.137) | 0.543 | – | – | – | – |
| 20 × 30 | Between-subject SDs | thetat | 10 | -0.0258 (0.0546) | 0.166 | 1 (0.0874) | 0.6 (0.156) | 0.874 | – | – | – | – |
| 20 × 30 | Individual subjects | kappa | 10 | – | 2.89 | 0.915 (0.114) | – | – | 0.592 | 0.485 | 0.681 | 0.619 |
| 20 × 30 | Individual subjects | thetat | 10 | – | 0.0709 | 0.95 (0.105) | – | – | 0.605 | 0.501 | 0.692 | 0.587 |
| 50 × 30 | Population means | kappa | 10 | -0.0178 (0.203) | 0.609 | 1 (0.0874) | 0.4 (0.156) | 2.39 | – | – | – | – |
| 50 × 30 | Population means | thetat | 10 | -0.00056 (0.00806) | 0.0242 | 0.8 (0.137) | 0.7 (0.149) | 0.0814 | – | – | – | – |
| 50 × 30 | Between-subject SDs | kappa | 10 | -0.0182 (0.0282) | 0.0865 | 1 (0.0874) | 0.5 (0.158) | 0.379 | – | – | – | – |
| 50 × 30 | Between-subject SDs | thetat | 10 | -0.0232 (0.0588) | 0.178 | 1 (0.0874) | 0.3 (0.149) | 0.546 | – | – | – | – |
| 50 × 30 | Individual subjects | kappa | 10 | – | 2.21 | 0.92 (0.113) | – | – | 0.523 | 0.454 | 0.585 | 0.544 |
| 50 × 30 | Individual subjects | thetat | 10 | – | 0.0755 | 0.924 (0.112) | – | – | 0.699 | 0.65 | 0.742 | 0.675 |
| 20 × 100 | Population means | kappa | 10 | 0.391 (0.25) | 0.846 | 0.9 (0.118) | 0.3 (0.149) | 2.77 | – | – | – | – |
| 20 × 100 | Population means | thetat | 10 | 2.94e-05 (0.00561) | 0.0168 | 1 (0.0874) | 0.6 (0.156) | 0.102 | – | – | – | – |
| 20 × 100 | Between-subject SDs | kappa | 10 | -0.0368 (0.0335) | 0.107 | 0.8 (0.137) | 0.4 (0.156) | 0.334 | – | – | – | – |
| 20 × 100 | Between-subject SDs | thetat | 10 | -0.0114 (0.0539) | 0.162 | 0.8 (0.137) | 0.2 (0.137) | 0.519 | – | – | – | – |
| 20 × 100 | Individual subjects | kappa | 10 | – | 1.8 | 0.93 (0.11) | – | – | 0.768 | 0.699 | 0.823 | 0.769 |
| 20 × 100 | Individual subjects | thetat | 10 | – | 0.0513 | 0.925 (0.112) | – | – | 0.858 | 0.813 | 0.893 | 0.852 |
| 50 × 100 | Population means | kappa | 10 | 0.283 (0.123) | 0.465 | 1 (0.0874) | 0.4 (0.156) | 1.79 | – | – | – | – |
| 50 × 100 | Population means | thetat | 10 | -0.00731 (0.00527) | 0.0174 | 1 (0.0874) | 0.3 (0.149) | 0.068 | – | – | – | – |
| 50 × 100 | Between-subject SDs | kappa | 10 | -0.000227 (0.0139) | 0.0416 | 1 (0.0874) | 0.6 (0.156) | 0.203 | – | – | – | – |
| 50 × 100 | Between-subject SDs | thetat | 10 | 0.0475 (0.0225) | 0.0825 | 0.9 (0.118) | 0.5 (0.158) | 0.311 | – | – | – | – |
| 50 × 100 | Individual subjects | kappa | 10 | – | 1.62 | 0.938 (0.108) | – | – | 0.797 | 0.761 | 0.828 | 0.778 |
| 50 × 100 | Individual subjects | thetat | 10 | – | 0.0523 | 0.95 (0.105) | – | – | 0.855 | 0.828 | 0.877 | 0.857 |
| 20 × 300 | Population means | kappa | 10 | -0.307 (0.162) | 0.574 | 1 (0.0874) | 0.3 (0.149) | 2.55 | – | – | – | – |
| 20 × 300 | Population means | thetat | 10 | 0.00142 (0.00555) | 0.0167 | 1 (0.0874) | 0.7 (0.149) | 0.0917 | – | – | – | – |
| 20 × 300 | Between-subject SDs | kappa | 10 | 0.0407 (0.0231) | 0.0805 | 0.9 (0.118) | 0.7 (0.149) | 0.275 | – | – | – | – |
| 20 × 300 | Between-subject SDs | thetat | 10 | 0.00405 (0.0249) | 0.0748 | 1 (0.0874) | 0.5 (0.158) | 0.407 | – | – | – | – |
| 20 × 300 | Individual subjects | kappa | 10 | – | 1.12 | 0.945 (0.106) | – | – | 0.934 | 0.911 | 0.95 | 0.933 |
| 20 × 300 | Individual subjects | thetat | 10 | – | 0.0338 | 0.935 (0.109) | – | – | 0.923 | 0.897 | 0.942 | 0.917 |
| 50 × 300 | Population means | kappa | 10 | -0.183 (0.116) | 0.393 | 1 (0.0874) | 0.4 (0.156) | 1.45 | – | – | – | – |
| 50 × 300 | Population means | thetat | 10 | -0.00119 (0.00306) | 0.00927 | 1 (0.0874) | 0.6 (0.156) | 0.0527 | – | – | – | – |
| 50 × 300 | Between-subject SDs | kappa | 10 | 0.00518 (0.00671) | 0.0208 | 1 (0.0874) | 0.6 (0.156) | 0.148 | – | – | – | – |
| 50 × 300 | Between-subject SDs | thetat | 10 | -0.0393 (0.0183) | 0.0674 | 1 (0.0874) | 0.2 (0.137) | 0.227 | – | – | – | – |
| 50 × 300 | Individual subjects | kappa | 10 | – | 1.02 | 0.94 (0.107) | – | – | 0.92 | 0.905 | 0.933 | 0.919 |
| 50 × 300 | Individual subjects | thetat | 10 | – | 0.0316 | 0.944 (0.106) | – | – | 0.934 | 0.922 | 0.945 | 0.942 |

Recovery by design. Values in brackets are Monte Carlo standard errors.
{.data filter=""}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Data sets `n_replications`
:   simulated data sets of the design

Bias `bias`
:   mean difference between estimate and true value

Error (RMSE) `rmse`
:   typical size of the difference between estimate and true value

95% coverage `coverage`
:   share of 95% intervals that contain the true value

Coverage, half `coverage_50`
:   share of the inner half intervals that contain the true value

Interval width `ci_width`
:   mean width of the 95% interval

r `r`
:   correlation of estimated with true subject values, over all fits

r, lower limit `r_low`
:   lower limit of the interval for r

r, upper limit `r_high`
:   upper limit of the interval for r

Median r `r_median`
:   correlation of estimated with true subject values in a typical
    single study

### Does the sampler work reliably?

Each square is one fit.

passedonly the effective sample size is lowfailed (Rhat or divergences)

20 × 30

10 of 10 passed, 14.7 s per fit

50 × 30

9 of 10 passed, 1 low ESS, 41.7 s per fit

20 × 100

9 of 10 passed, 1 low ESS, 44.3 s per fit

50 × 100

10 of 10 passed, 99.2 s per fit

20 × 300

10 of 10 passed, 150 s per fit

50 × 300

10 of 10 passed, 330 s per fit

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Convergence by design (6 rows)

| Design | Fits | Passed all checks | Pass rate | Largest Rhat | Smallest bulk ESS | Smallest tail ESS | Divergences | Seconds per fit | Failed | Low ESS only |
|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | 10 | 10 | 1 (0.0874) | 1.01 | 409 | 312 | 0 | 14.7 | 0 | 0 |
| 50 × 30 | 10 | 9 | 0.9 (0.118) | 1.03 | 222 | 394 | 0 | 41.7 | 0 | 1 |
| 20 × 100 | 10 | 9 | 0.9 (0.118) | 1.01 | 308 | 765 | 0 | 44.3 | 0 | 1 |
| 50 × 100 | 10 | 10 | 1 (0.0874) | 1.01 | 526 | 1310 | 0 | 99.2 | 0 | 0 |
| 20 × 300 | 10 | 10 | 1 (0.0874) | 1.01 | 595 | 1000 | 0 | 150 | 0 | 0 |
| 50 × 300 | 10 | 10 | 1 (0.0874) | 1.01 | 477 | 940 | 0 | 330 | 0 | 0 |

Convergence by design. Values in brackets are Monte Carlo standard
errors. {.data filter=""}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Fits `n_cells`
:   number of fits

Passed all checks `n_converged`
:   fits that passed every convergence check

Pass rate `pass_rate`
:   share of fits that passed every convergence check

Largest Rhat `max_rhat`
:   over the fits of the design

Smallest bulk ESS `min_ess_bulk`
:   effective sample size

Smallest tail ESS `min_ess_tail`
:   effective sample size

Divergences `n_divergent`
:   divergent transitions

Seconds per fit `median_fit_seconds`
:   median

Failed `n_failed_rhat_divergent`
:   fits over the Rhat or divergence limit, and data sets without a fit

Low ESS only `n_low_ess_only`
:   fits whose only problem is a low effective sample size

### More results

The remaining numbers of the card.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Correlations between parameters by design (6 rows)

| Design | Parameter | Data sets | True value | Mean estimate | Bias | Error (RMSE) | 95% coverage | Interval width | Mean z | False positives |
|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | kappa – thetat | 10 | 0 | -0.0629 | -0.0629 (0.0553) | 0.178 | 1 (0.0874) | 1.5 | -0.137 (0.127) | 0 (0.0874) |
| 50 × 30 | kappa – thetat | 10 | 0 | -0.0494 | -0.0494 (0.106) | 0.321 | 0.9 (0.118) | 1.29 | -0.175 (0.343) | 0.1 (0.118) |
| 20 × 100 | kappa – thetat | 10 | 0 | 0.00328 | 0.00328 (0.0865) | 0.259 | 1 (0.0874) | 1.19 | 0.011 (0.275) | 0 (0.0874) |
| 50 × 100 | kappa – thetat | 10 | 0 | 0.0433 | 0.0433 (0.0738) | 0.226 | 1 (0.0874) | 0.75 | 0.192 (0.366) | 0 (0.0874) |
| 20 × 300 | kappa – thetat | 10 | 0 | -0.0016 | -0.0016 (0.058) | 0.174 | 1 (0.0874) | 0.892 | 0.00472 (0.242) | 0 (0.0874) |
| 50 × 300 | kappa – thetat | 10 | 0 | 0.0422 | 0.0422 (0.0442) | 0.139 | 0.9 (0.118) | 0.615 | 0.298 (0.293) | 0.1 (0.118) |

Correlations between parameters by design. Values in brackets are Monte
Carlo standard errors. {.data filter=""}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Data sets `n_replications`
:   simulated data sets of the design

True value `true_value`
:   value the data were simulated with

Mean estimate `mean_estimate`
:   average over the data sets

Bias `bias`
:   mean difference between estimate and true value

Error (RMSE) `rmse`
:   typical size of the difference between estimate and true value

95% coverage `coverage`
:   share of 95% intervals that contain the true value

Interval width `ci_width`
:   mean width of the 95% interval

Mean z `z_mean`
:   average error in units of the posterior SD

False positives `false_positive_rate`
:   share of fits whose interval excludes zero although the true
    correlation is zero

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Identifiability by design (24 rows)

| Design | Estimate | Parameter | Mean z | SD of z | Contraction |
|----|----|----|----|----|----|
| 20 × 30 | Population means | kappa | 0.0232 (0.307) | 0.971 (0.229) | 0.984 |
| 20 × 30 | Population means | thetat | 0.0102 (0.256) | 0.809 (0.191) | 0.99 |
| 20 × 30 | Between-subject SDs | kappa | 0.0497 (0.42) | 1.33 (0.313) | 0.978 |
| 20 × 30 | Between-subject SDs | thetat | -0.113 (0.249) | 0.786 (0.185) | 0.949 |
| 50 × 30 | Population means | kappa | -0.137 (0.342) | 1.08 (0.255) | 0.994 |
| 50 × 30 | Population means | thetat | -0.085 (0.372) | 1.18 (0.277) | 0.996 |
| 50 × 30 | Between-subject SDs | kappa | -0.159 (0.298) | 0.941 (0.222) | 0.99 |
| 50 × 30 | Between-subject SDs | thetat | -0.133 (0.428) | 1.35 (0.319) | 0.981 |
| 20 × 100 | Population means | kappa | 0.582 (0.379) | 1.2 (0.283) | 0.993 |
| 20 × 100 | Population means | thetat | -0.0317 (0.22) | 0.695 (0.164) | 0.994 |
| 20 × 100 | Between-subject SDs | kappa | -0.432 (0.402) | 1.27 (0.3) | 0.992 |
| 20 × 100 | Between-subject SDs | thetat | -0.154 (0.407) | 1.29 (0.304) | 0.982 |
| 50 × 100 | Population means | kappa | 0.617 (0.277) | 0.877 (0.207) | 0.997 |
| 50 × 100 | Population means | thetat | -0.438 (0.313) | 0.99 (0.233) | 0.998 |
| 50 × 100 | Between-subject SDs | kappa | 0.0407 (0.271) | 0.857 (0.202) | 0.997 |
| 50 × 100 | Between-subject SDs | thetat | 0.614 (0.269) | 0.85 (0.2) | 0.994 |
| 20 × 300 | Population means | kappa | -0.515 (0.256) | 0.808 (0.191) | 0.993 |
| 20 × 300 | Population means | thetat | 0.00908 (0.235) | 0.742 (0.175) | 0.995 |
| 20 × 300 | Between-subject SDs | kappa | 0.59 (0.268) | 0.849 (0.2) | 0.995 |
| 20 × 300 | Between-subject SDs | thetat | 0.0756 (0.243) | 0.769 (0.181) | 0.989 |
| 50 × 300 | Population means | kappa | -0.474 (0.315) | 0.997 (0.235) | 0.998 |
| 50 × 300 | Population means | thetat | -0.0987 (0.239) | 0.757 (0.178) | 0.998 |
| 50 × 300 | Between-subject SDs | kappa | 0.181 (0.176) | 0.557 (0.131) | 0.998 |
| 50 × 300 | Between-subject SDs | thetat | -0.689 (0.329) | 1.04 (0.245) | 0.997 |

Identifiability by design. Values in brackets are Monte Carlo standard
errors. {.data filter=""}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)What
the numbers are

Mean z `z_mean`
:   average error in units of the posterior SD

SD of z `z_sd`
:   spread of the errors in units of the posterior SD, one when the
    stated uncertainty matches them

Contraction `contraction`
:   how much the data narrow the prior, one at most

## How the check was run

Plan: simulated values and
designs![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

Model
:   mixture2p

Plan version
:   0.1.0

Plan hash
:   8a51ee0eb870c3430d6a9d90a03cac2b

Defaults
:   bmmtools 0.3.0 entry

Reference design
:   100 trials and more (the grid's second number of trials)

Data generator
:   –

Owner
:   Gidon Frischkorn

| Parameter | Population mean | Between-subject SD |
|-----------|-----------------|--------------------|
| kappa     | 2.08            | 0.3                |
| thetat    | 1.1             | 0.5                |

True values on the link scale {.data}

The plan's recovery grid, each design 10 times under the seed 2603:

| Subjects | Trials per person |
|----------|-------------------|
| 20       | 30                |
| 50       | 30                |
| 20       | 100               |
| 50       | 100               |
| 20       | 300               |
| 50       | 300               |

Designs of the recovery {.data}

Sampler settings of the
plan![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Check | Design | Settings |
|----|----|----|
| Parameter recovery | 6 designs, 10 data sets each | chains 4; iter 2000; warmup 1000; cores 4; backend cmdstanr |
| Simulation-based calibration | 20 subjects, 50 trials, 100 data sets | chains 2; iter 500; backend cmdstanr |
| Prior predictive check | 20 subjects, 50 trials, 500 draws | chains 2; iter 1000; backend cmdstanr |

Sampler settings {.data}

Prior of the
calibration![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

The calibration's prior: these rows, in place of bmm's defaults for the
parameters they name.

| Prior            | Class | Coefficient | Parameter (nlpar) |
|------------------|-------|-------------|-------------------|
| `normal(2, 0.5)` | b     | Intercept   | kappa             |
| `normal(0, 0.3)` | sd    | –           | kappa             |
| `normal(0, 0.5)` | sd    | –           | thetat            |

Prior of the calibration {.data}

On a bmm development build (1.4.1.9000, built 2026-09-04), whose default
SD prior on log kappa is a half student_t(3, 0, 2.5), that prior drew
values (9.5 on 2 of 20 draws, measured 2026-09-16) at which rmixture2p()
overflows the node stack. The defaults of bmm 1.4.1 from CRAN, a
normal(2, 1) kappa intercept and exponential(1) SDs, rarely reach such
values. The calibration keeps a narrower prior on the kappa intercept
and both SDs, so that it does not move with bmm’s defaults.

A calibration speaks for the region of its prior only; the recovery fits
under bmm's default priors.

Software, machine and
time![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

bmm
:   1.4.1

bmmtools
:   0.3.0

Judged by
:   bmmtools 0.3.1.9000

brms
:   2.23.0

cmdstanr
:   0.9.0

CmdStan
:   2.40.0

R
:   4.6.1

Platform
:   aarch64-apple-darwin23

CPU
:   Apple M3 Max

Started
:   2026-10-29 05:20:45 UTC

Seconds
:   0.248

### Seconds per check

Run record
:   0.248

Prior predictive check
:   39, read from an earlier run

Simulation-based calibration
:   752, read from an earlier run

Parameter recovery
:   7330, read from an earlier run

Computation
:   0.00894, read from an earlier run

Identifiability
:   0.0929, read from an earlier run

Individual differences
:   0.00991, read from an earlier run

Data requirements
:   0.102, read from an earlier run

Agreement
:   0.977, read from an earlier run

The run was resumed: Started and Seconds are those of its last call. The
time of a check is that of the call that finished it, without fits read
from an earlier call.

Changes since an earlier resultNone
compared![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

The result holds no comparison with an earlier one.

What “validated”
means![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

Validated means that every check that counts for the verdict met the
criterion printed with it, under the plan whose version and hash are
named here; it is not a claim about any other plan.

The stored headline of this result: complete, not validated (stages
Implementation (SBC)).

The run was made with bmmtools 0.3.0 and is judged here by bmmtools
0.3.1.9000. Criteria that the plan does not set, and the way each
criterion is computed, are those of the judging version, so a verdict
can differ from the one given when the run was made.

Reported without counting for the verdict, by default: Prior predictive
check, Identifiability, Data requirements.

The verdicts of such a check are listed; one that fails here does not
withhold “validated”, but the check still has to run for the card to be
complete.

Zhang, W., & Luck, S. J. (2008). Discrete fixed-resolution
representations in visual working memory. Nature, 453(7192), 233-235.
https://doi.org/10.1038/nature06860
