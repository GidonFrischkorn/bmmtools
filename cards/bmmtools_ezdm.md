## Checks at a glance

Every data set here was simulated from known values. The card shows
whether the model returns them, not whether it describes people.

### Count for the verdict (4)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Is
the stated uncertainty right?Simulation-based
calibrationPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Parameters outside the expected range | 0 of 6 | none | Passed |
| Fits with a failed convergence check5 of 100 fits flagged; the criterion allows up to 0.05 (5 of 100) | 5% | at most 5% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- no ranked variable outside SBC's 95% simultaneous ECDF bandvalue 0;
  met
- at most a share of 0.05 of the fits with a failed check (Rhat above
  1.05, rank ESS ratio below 0.5, or missing diagnostics, from SBC's
  Rhat and ESS of each fit's draws taken as one chain); the value is the
  share of fits flagged, and a fit that fails two checks counts
  oncevalue 0.05; met; 5 of 100 fits flagged; the criterion allows up to
  0.05 (5 of 100)

#### Where the true values fall among the estimates

If the stated uncertainty is right, the line stays inside the shaded
range. A line that leaves it at the top means the model tends to
estimate too high; at the bottom, too low; at both, that the intervals
are too narrow or too wide.

##### drift, population mean inside the range

##### bound, population mean inside the range

##### ndt, population mean inside the range

##### drift, between-subject SD inside the range

##### bound, between-subject SD inside the range

##### ndt, between-subject SD inside the range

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
:   4

Fits with a low rank ESS
:   2

Fits with a missing diagnostic
:   0

| Parameter                                          | Expected range |
|----------------------------------------------------|----------------|
| drift, population mean `b_drift_Intercept`         | inside         |
| bound, population mean `b_bound_Intercept`         | inside         |
| ndt, population mean `b_ndt_Intercept`             | inside         |
| drift, between-subject SD `sd_id__drift_Intercept` | inside         |
| bound, between-subject SD `sd_id__bound_Intercept` | inside         |
| ndt, between-subject SD `sd_id__ndt_Intercept`     | inside         |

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

Stage “Implementation (SBC)” of the run, ran in 304 seconds.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the fits return the true values?Parameter
recoveryPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Intervals that contain the true value: population means | 93.3% | not reliably below 95% | Passed |
| Intervals that contain the true value: between-subject SDs | 88.3% | not reliably below 95% | Passed |
| Largest average error, in posterior SDs (100 trials and more) | 0.223 | at most 0.5 | Passed |
| Intervals that contain the true value: individual subjects | 93.1% | at least 90% | Passed |
| Simulated data sets per design | 10 | at least 10 | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- 95% interval coverage of every population parameter, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of parametersvalue 0.933; met
- 95% interval coverage of every between-subject SD, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of SDsvalue 0.883; met
- mean z-score within +/-0.5 for every population parameter over the
  fits at 100 trials and abovevalue 0.223; met
- subject-level 95% interval coverage of at least 0.9 for every
  subject-varying parameter, the mean over all fits of each fit's
  sharevalue 0.931; met
- at least 10 replications per designvalue 10; met

| Kind of estimate    | Parameter | Mean z          |
|---------------------|-----------|-----------------|
| Population means    | drift     | 0.223 (0.163)   |
| Population means    | bound     | -0.0204 (0.159) |
| Population means    | ndt       | 0.0292 (0.139)  |
| Between-subject SDs | drift     | 0.419 (0.133)   |
| Between-subject SDs | bound     | 0.0179 (0.183)  |
| Between-subject SDs | ndt       | 0.179 (0.139)   |

Parameter recovery, designs from 100 trials, by kind of estimate and
parameter. Values in brackets are Monte Carlo standard errors. {.data}

| Parameter | 95% coverage    |
|-----------|-----------------|
| drift     | 0.939 (0.00684) |
| bound     | 0.931 (0.00799) |
| ndt       | 0.938 (0.00706) |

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

Stage “Recovery” of the run, ran in 538 seconds, read from an earlier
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
:   51

Pass rate
:   0.85 (0.0475)

Largest Rhat
:   1.03

Smallest bulk ESS
:   213

Smallest tail ESS
:   297

Divergences
:   91

Seconds per fit
:   7.83

Failed
:   2

Low ESS only
:   7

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

Stage “Computation” of the run, ran in 0.0114 seconds, read from an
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

Stage “Individual differences” of the run, ran in 0.0128 seconds, read
from an earlier run.

### Reported, do not change the verdict (3)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the priors produce plausible data?Prior predictive
checkPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Simulated data at the floor or ceiling of the scale | 1.51% | at most 10% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- largest floor or ceiling rate of the prior predictive draws under the
  calibration's prior at most 0.1value 0.0151; met

The plan's design and sampler for this check: 20 subjects, 50 trials,
500 draws, 2 chains, 1000 iterations, seed 2604.

Mean RT is judged against a plausibility range of 0.15 to 5 s, the
owner’s convention and not a bound of the response: bmm’s predictions
for ezdm give mean RT only, not accuracy.

The verdict is judged on the draws under the [calibration's
prior](#how-prior); the draws under bmm's default priors are reported,
not judged.

| Prior | At the floor | At the ceiling | Median | Upper tenth | Upper twentieth |
|----|----|----|----|----|----|
| bmm's default priors | 0.0695 (0.0115) | 0.0155 (0.00585) | 0.444 | 1.28 | 1.98 |
| the calibration's prior | 0.0151 (0.00579) | 0.0013 (0.00256) | 0.464 | 1 | 1.29 |

Prior predictive check, mean_rt, by prior. Values in brackets are Monte
Carlo standard errors. {.data}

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

Stage “Prior predictive” of the run, ran in 1.44 seconds.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the data determine the
parameters?IdentifiabilityPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| How much the data narrow the prior (largest design, 50 × 300) | 0.996 | above 0 | Passed |
| Largest average error, in posterior SDs (largest design, 50 × 300) | 0.159 | at most 2 | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- contraction above 0 for every population parameter at the largest
  design (50 x 300)value 0.996; met
- mean z-score within +/-2 for every population parameter at the largest
  design (50 x 300)value 0.159; met

The numbers of each design are under [More results](#more).

Reported without counting for the verdict, by default.

Stage “Identifiability” of the run, ran in 0.11 seconds, read from an
earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDEyaDEwIiAvPjwvc3ZnPg==)How
many trials does a study need?Data requirements300
trials![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Trials per person from which the lower limit of r is at least 0.8 (50 subjects) | 300 | reached in the grid | Passed |
| Intervals that contain the true value: population means | 93.3% | not reliably below 95% | Passed |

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
  by the number of parameters (the recovery stage's test)value 0.933;
  met

The read-off at a lower limit of 0.8 is a convention, not a finding; the
other columns show how the answer moves with the bar. The row “all” is
the largest read-off over the parameters, and a dash means the grid does
not reach the bar.

| Parameter | Trials for r of 0.7 | Trials for r of 0.8 | Trials for r of 0.9 |
|-----------|---------------------|---------------------|---------------------|
| bound     | 30                  | 100                 | 100                 |
| drift     | 100                 | 300                 | –                   |
| ndt       | 30                  | 30                  | 100                 |
| all       | 100                 | 300                 | –                   |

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

Stage “Data requirements” of the run, ran in 0.122 seconds, read from an
earlier run.

### Not run or not applicable (3)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDEyaDEwIiAvPjwvc3ZnPg==)Does
it agree with another implementation?AgreementNot
applicable![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

**Not applicable**: no reference implementation

Criterion: reported, not judged.

Stage “Agreement” of the run.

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

#### drift true value 1.5, contained in 56 of 60 intervals (all designs)

#### bound true value 1, contained in 59 of 60 intervals (all designs)

#### ndt true value 0.3, contained in 60 of 60 intervals (all designs)

**Between-subject SDs**

#### drift true value 0.3, contained in 56 of 60 intervals (all designs)

#### bound true value 0.2, contained in 57 of 60 intervals (all designs)

#### ndt true value 0.2, contained in 53 of 60 intervals (all designs)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Every estimate and its interval (120 rows)

| Design | Data set | drift | bound | ndt |
|----|----|----|----|----|
| 20 × 30 | 1 | 1.48 (1.23 to 1.73) | 1.01 (0.922 to 1.12) | 0.313 (0.278 to 0.35) |
| 20 × 30 | 2 | 1.47 (1.19 to 1.77) | 1.02 (0.905 to 1.15) | 0.293 (0.263 to 0.321) |
| 20 × 30 | 3 | 1.55 (1.34 to 1.77) | 1.09 (0.969 to 1.22) | 0.271 (0.238 to 0.301) |
| 20 × 30 | 4 | 1.57 (1.34 to 1.81) | 0.978 (0.903 to 1.06) | 0.299 (0.266 to 0.33) |
| 20 × 30 | 5 | 1.43 (1.19 to 1.68) | 0.959 (0.861 to 1.08) | 0.303 (0.27 to 0.332) |
| 20 × 30 | 6 | 1.66 (1.38 to 1.96) | 1.01 (0.883 to 1.15) | 0.301 (0.263 to 0.34) |
| 20 × 30 | 7 | 1.66 (1.42 to 1.93) | 0.961 (0.847 to 1.09) | 0.309 (0.287 to 0.331) |
| 20 × 30 | 8 | 1.61 (1.29 to 1.94) | 1.06 (0.96 to 1.16) | 0.281 (0.238 to 0.325) |
| 20 × 30 | 9 | 1.44 (1.17 to 1.69) | 1.02 (0.898 to 1.15) | 0.289 (0.245 to 0.331) |
| 20 × 30 | 10 | 1.28 (1.05 to 1.498) **misses** | 1.1 (0.972 to 1.23) | 0.291 (0.252 to 0.329) |
| 50 × 30 | 1 | 1.47 (1.31 to 1.64) | 1.01 (0.937 to 1.1) | 0.32 (0.294 to 0.345) |
| 50 × 30 | 2 | 1.39 (1.26 to 1.52) | 0.995 (0.931 to 1.06) | 0.301 (0.28 to 0.322) |
| 50 × 30 | 3 | 1.57 (1.44 to 1.7) | 0.993 (0.93 to 1.06) | 0.29 (0.264 to 0.317) |
| 50 × 30 | 4 | 1.4 (1.27 to 1.53) | 0.997 (0.932 to 1.07) | 0.303 (0.283 to 0.324) |
| 50 × 30 | 5 | 1.42 (1.28 to 1.56) | 0.968 (0.902 to 1.04) | 0.308 (0.289 to 0.327) |
| 50 × 30 | 6 | 1.62 (1.45 to 1.79) | 1.03 (0.961 to 1.11) | 0.287 (0.265 to 0.307) |
| 50 × 30 | 7 | 1.6 (1.45 to 1.76) | 0.973 (0.901 to 1.05) | 0.306 (0.283 to 0.328) |
| 50 × 30 | 8 | 1.6 (1.45 to 1.78) | 1.01 (0.937 to 1.09) | 0.289 (0.266 to 0.313) |
| 50 × 30 | 9 | 1.68 (1.49 to 1.86) | 0.957 (0.895 to 1.03) | 0.3 (0.275 to 0.324) |
| 50 × 30 | 10 | 1.49 (1.35 to 1.64) | 0.992 (0.936 to 1.05) | 0.303 (0.275 to 0.332) |
| 20 × 100 | 1 | 1.47 (1.3 to 1.64) | 1 (0.893 to 1.12) | 0.315 (0.289 to 0.342) |
| 20 × 100 | 2 | 1.56 (1.39 to 1.72) | 0.99 (0.898 to 1.09) | 0.309 (0.279 to 0.342) |
| 20 × 100 | 3 | 1.5 (1.26 to 1.75) | 0.962 (0.844 to 1.1) | 0.311 (0.28 to 0.345) |
| 20 × 100 | 4 | 1.67 (1.42 to 1.91) | 1.05 (0.937 to 1.19) | 0.3 (0.268 to 0.334) |
| 20 × 100 | 5 | 1.62 (1.47 to 1.77) | 1 (0.895 to 1.12) | 0.313 (0.279 to 0.35) |
| 20 × 100 | 6 | 1.62 (1.41 to 1.83) | 1.06 (0.974 to 1.16) | 0.292 (0.262 to 0.324) |
| 20 × 100 | 7 | 1.57 (1.44 to 1.7) | 1.05 (0.947 to 1.16) | 0.297 (0.266 to 0.329) |
| 20 × 100 | 8 | 1.44 (1.24 to 1.65) | 0.957 (0.867 to 1.06) | 0.289 (0.259 to 0.323) |
| 20 × 100 | 9 | 1.56 (1.4 to 1.74) | 1.03 (0.951 to 1.11) | 0.313 (0.282 to 0.345) |
| 20 × 100 | 10 | 1.52 (1.3 to 1.74) | 0.974 (0.892 to 1.07) | 0.292 (0.262 to 0.32) |
| 50 × 100 | 1 | 1.58 (1.48 to 1.69) | 0.991 (0.936 to 1.05) | 0.295 (0.279 to 0.311) |
| 50 × 100 | 2 | 1.64 (1.52 to 1.76) **misses** | 1.06 (0.992 to 1.13) | 0.305 (0.29 to 0.321) |
| 50 × 100 | 3 | 1.54 (1.43 to 1.65) | 1.01 (0.955 to 1.08) | 0.308 (0.29 to 0.328) |
| 50 × 100 | 4 | 1.51 (1.41 to 1.61) | 0.977 (0.912 to 1.05) | 0.29 (0.273 to 0.307) |
| 50 × 100 | 5 | 1.37 (1.26 to 1.47) **misses** | 0.922 (0.869 to 0.98) **misses** | 0.296 (0.276 to 0.317) |
| 50 × 100 | 6 | 1.52 (1.41 to 1.63) | 1.07 (0.988 to 1.16) | 0.284 (0.267 to 0.302) |
| 50 × 100 | 7 | 1.55 (1.44 to 1.66) | 1.01 (0.963 to 1.05) | 0.301 (0.283 to 0.32) |
| 50 × 100 | 8 | 1.51 (1.4 to 1.63) | 1.04 (0.975 to 1.12) | 0.295 (0.28 to 0.309) |
| 50 × 100 | 9 | 1.59 (1.47 to 1.71) | 0.969 (0.914 to 1.03) | 0.313 (0.293 to 0.334) |
| 50 × 100 | 10 | 1.5 (1.36 to 1.63) | 0.958 (0.893 to 1.03) | 0.307 (0.287 to 0.326) |
| 20 × 300 | 1 | 1.45 (1.25 to 1.65) | 1.03 (0.935 to 1.14) | 0.29 (0.268 to 0.314) |
| 20 × 300 | 2 | 1.43 (1.28 to 1.58) | 0.949 (0.86 to 1.05) | 0.324 (0.292 to 0.357) |
| 20 × 300 | 3 | 1.6 (1.42 to 1.78) | 0.991 (0.924 to 1.07) | 0.31 (0.281 to 0.339) |
| 20 × 300 | 4 | 1.49 (1.33 to 1.66) | 1.03 (0.936 to 1.13) | 0.294 (0.262 to 0.333) |
| 20 × 300 | 5 | 1.44 (1.29 to 1.59) | 1.01 (0.894 to 1.14) | 0.305 (0.281 to 0.332) |
| 20 × 300 | 6 | 1.46 (1.25 to 1.68) | 0.946 (0.892 to 1.01) | 0.317 (0.289 to 0.35) |
| 20 × 300 | 7 | 1.52 (1.36 to 1.69) | 1.06 (0.97 to 1.17) | 0.285 (0.257 to 0.317) |
| 20 × 300 | 8 | 1.48 (1.27 to 1.69) | 0.97 (0.886 to 1.07) | 0.291 (0.261 to 0.323) |
| 20 × 300 | 9 | 1.48 (1.34 to 1.62) | 1.02 (0.924 to 1.13) | 0.303 (0.277 to 0.329) |
| 20 × 300 | 10 | 1.47 (1.32 to 1.63) | 1.02 (0.934 to 1.12) | 0.275 (0.242 to 0.313) |
| 50 × 300 | 1 | 1.49 (1.4 to 1.59) | 0.97 (0.916 to 1.03) | 0.314 (0.295 to 0.333) |
| 50 × 300 | 2 | 1.5 (1.41 to 1.6) | 0.982 (0.929 to 1.03) | 0.303 (0.288 to 0.32) |
| 50 × 300 | 3 | 1.64 (1.55 to 1.74) **misses** | 1.05 (0.985 to 1.12) | 0.293 (0.275 to 0.31) |
| 50 × 300 | 4 | 1.44 (1.35 to 1.53) | 1.01 (0.951 to 1.07) | 0.304 (0.287 to 0.32) |
| 50 × 300 | 5 | 1.54 (1.44 to 1.63) | 0.992 (0.933 to 1.06) | 0.308 (0.291 to 0.327) |
| 50 × 300 | 6 | 1.44 (1.33 to 1.55) | 0.954 (0.906 to 1.01) | 0.296 (0.28 to 0.311) |
| 50 × 300 | 7 | 1.5 (1.41 to 1.6) | 0.985 (0.938 to 1.04) | 0.286 (0.267 to 0.307) |
| 50 × 300 | 8 | 1.47 (1.36 to 1.58) | 1.01 (0.949 to 1.07) | 0.295 (0.279 to 0.313) |
| 50 × 300 | 9 | 1.5 (1.4 to 1.6) | 1.04 (0.979 to 1.09) | 0.312 (0.294 to 0.33) |
| 50 × 300 | 10 | 1.46 (1.36 to 1.56) | 0.986 (0.94 to 1.03) | 0.292 (0.274 to 0.311) |

Every estimate and its interval, population means {.data filter=""}

| Design | Data set | drift | bound | ndt |
|----|----|----|----|----|
| 20 × 30 | 1 | 0.321 (0.0311 to 0.639) | 0.158 (0.0734 to 0.272) | 0.207 (0.127 to 0.326) |
| 20 × 30 | 2 | 0.436 (0.0906 to 0.804) | 0.207 (0.112 to 0.343) | 0.144 (0.0734 to 0.261) |
| 20 × 30 | 3 | 0.211 (0.0152 to 0.499) | 0.2 (0.103 to 0.325) | 0.165 (0.0579 to 0.296) |
| 20 × 30 | 4 | 0.183 (0.00767 to 0.54) | 0.096 (0.00523 to 0.203) | 0.177 (0.106 to 0.277) |
| 20 × 30 | 5 | 0.24 (0.0147 to 0.577) | 0.174 (0.0894 to 0.295) | 0.158 (0.0912 to 0.265) |
| 20 × 30 | 6 | 0.432 (0.0726 to 0.816) | 0.255 (0.15 to 0.398) | 0.232 (0.148 to 0.367) |
| 20 × 30 | 7 | 0.305 (0.0219 to 0.693) | 0.231 (0.15 to 0.354) | 0.0882 (0.0161 to 0.178) **misses** |
| 20 × 30 | 8 | 0.554 (0.268 to 0.926) | 0.134 (0.0122 to 0.255) | 0.292 (0.192 to 0.448) |
| 20 × 30 | 9 | 0.315 (0.0315 to 0.66) | 0.223 (0.131 to 0.361) | 0.286 (0.188 to 0.446) |
| 20 × 30 | 10 | 0.289 (0.0357 to 0.573) | 0.224 (0.135 to 0.353) | 0.224 (0.132 to 0.37) |
| 50 × 30 | 1 | 0.388 (0.198 to 0.591) | 0.248 (0.187 to 0.325) | 0.228 (0.176 to 0.301) |
| 50 × 30 | 2 | 0.149 (0.00759 to 0.363) | 0.177 (0.124 to 0.244) | 0.195 (0.142 to 0.265) |
| 50 × 30 | 3 | 0.12 (0.00441 to 0.351) | 0.175 (0.117 to 0.24) | 0.276 (0.216 to 0.361) **misses** |
| 50 × 30 | 4 | 0.184 (0.0119 to 0.385) | 0.195 (0.135 to 0.267) | 0.193 (0.143 to 0.257) |
| 50 × 30 | 5 | 0.191 (0.0125 to 0.429) | 0.201 (0.14 to 0.271) | 0.172 (0.127 to 0.229) |
| 50 × 30 | 6 | 0.402 (0.204 to 0.608) | 0.187 (0.129 to 0.258) | 0.198 (0.137 to 0.271) |
| 50 × 30 | 7 | 0.307 (0.0241 to 0.539) | 0.214 (0.155 to 0.288) | 0.214 (0.161 to 0.282) |
| 50 × 30 | 8 | 0.311 (0.052 to 0.527) | 0.224 (0.163 to 0.306) | 0.237 (0.176 to 0.311) |
| 50 × 30 | 9 | 0.435 (0.25 to 0.643) | 0.176 (0.121 to 0.247) | 0.258 (0.203 to 0.333) **misses** |
| 50 × 30 | 10 | 0.227 (0.0166 to 0.45) | 0.144 (0.0831 to 0.21) | 0.29 (0.229 to 0.374) **misses** |
| 20 × 100 | 1 | 0.269 (0.0787 to 0.491) | 0.241 (0.17 to 0.361) | 0.156 (0.101 to 0.244) |
| 20 × 100 | 2 | 0.26 (0.119 to 0.444) | 0.193 (0.133 to 0.289) | 0.209 (0.147 to 0.322) |
| 20 × 100 | 3 | 0.461 (0.283 to 0.716) | 0.278 (0.191 to 0.416) | 0.207 (0.145 to 0.314) |
| 20 × 100 | 4 | 0.482 (0.312 to 0.748) **misses** | 0.246 (0.172 to 0.362) | 0.236 (0.167 to 0.354) |
| 20 × 100 | 5 | 0.217 (0.0215 to 0.442) | 0.229 (0.163 to 0.346) | 0.228 (0.164 to 0.336) |
| 20 × 100 | 6 | 0.404 (0.25 to 0.63) | 0.173 (0.114 to 0.266) | 0.214 (0.147 to 0.323) |
| 20 × 100 | 7 | 0.155 (0.0164 to 0.333) | 0.212 (0.149 to 0.311) | 0.212 (0.145 to 0.326) |
| 20 × 100 | 8 | 0.352 (0.208 to 0.569) | 0.192 (0.132 to 0.287) | 0.225 (0.159 to 0.339) |
| 20 × 100 | 9 | 0.278 (0.114 to 0.479) | 0.145 (0.092 to 0.224) | 0.207 (0.144 to 0.311) |
| 20 × 100 | 10 | 0.414 (0.25 to 0.648) | 0.174 (0.121 to 0.259) | 0.207 (0.146 to 0.315) |
| 50 × 100 | 1 | 0.277 (0.174 to 0.387) | 0.19 (0.149 to 0.245) | 0.173 (0.136 to 0.222) |
| 50 × 100 | 2 | 0.352 (0.253 to 0.48) | 0.212 (0.167 to 0.269) | 0.162 (0.127 to 0.212) |
| 50 × 100 | 3 | 0.292 (0.198 to 0.406) | 0.189 (0.147 to 0.241) | 0.203 (0.165 to 0.257) |
| 50 × 100 | 4 | 0.253 (0.158 to 0.363) | 0.226 (0.183 to 0.286) | 0.203 (0.162 to 0.259) |
| 50 × 100 | 5 | 0.267 (0.17 to 0.38) | 0.193 (0.153 to 0.247) | 0.232 (0.188 to 0.291) |
| 50 × 100 | 6 | 0.311 (0.223 to 0.426) | 0.269 (0.217 to 0.34) **misses** | 0.202 (0.158 to 0.258) |
| 50 × 100 | 7 | 0.293 (0.197 to 0.41) | 0.14 (0.108 to 0.184) **misses** | 0.205 (0.164 to 0.261) |
| 50 × 100 | 8 | 0.316 (0.223 to 0.429) | 0.228 (0.182 to 0.285) | 0.152 (0.119 to 0.199) **misses** |
| 50 × 100 | 9 | 0.324 (0.225 to 0.448) | 0.19 (0.151 to 0.244) | 0.218 (0.176 to 0.278) |
| 50 × 100 | 10 | 0.377 (0.278 to 0.506) | 0.248 (0.1998 to 0.313) | 0.214 (0.171 to 0.271) |
| 20 × 300 | 1 | 0.408 (0.292 to 0.603) | 0.213 (0.155 to 0.308) | 0.173 (0.125 to 0.254) |
| 20 × 300 | 2 | 0.307 (0.208 to 0.463) | 0.214 (0.158 to 0.306) | 0.222 (0.161 to 0.319) |
| 20 × 300 | 3 | 0.374 (0.259 to 0.553) | 0.151 (0.107 to 0.224) | 0.2 (0.147 to 0.289) |
| 20 × 300 | 4 | 0.322 (0.22 to 0.493) | 0.194 (0.139 to 0.288) | 0.259 (0.186 to 0.374) |
| 20 × 300 | 5 | 0.301 (0.199 to 0.46) | 0.259 (0.192 to 0.37) | 0.178 (0.125 to 0.263) |
| 20 × 300 | 6 | 0.436 (0.311 to 0.649) **misses** | 0.122 (0.0855 to 0.18) **misses** | 0.205 (0.15 to 0.3) |
| 20 × 300 | 7 | 0.33 (0.225 to 0.503) | 0.2 (0.146 to 0.289) | 0.215 (0.154 to 0.316) |
| 20 × 300 | 8 | 0.439 (0.312 to 0.632) **misses** | 0.196 (0.142 to 0.287) | 0.234 (0.171 to 0.338) |
| 20 × 300 | 9 | 0.269 (0.175 to 0.424) | 0.206 (0.151 to 0.298) | 0.174 (0.125 to 0.26) |
| 20 × 300 | 10 | 0.336 (0.234 to 0.499) | 0.197 (0.141 to 0.292) | 0.278 (0.204 to 0.393) **misses** |
| 50 × 300 | 1 | 0.312 (0.247 to 0.401) | 0.203 (0.167 to 0.253) | 0.219 (0.18 to 0.273) |
| 50 × 300 | 2 | 0.302 (0.236 to 0.383) | 0.184 (0.151 to 0.233) | 0.172 (0.141 to 0.215) |
| 50 × 300 | 3 | 0.292 (0.228 to 0.374) | 0.229 (0.188 to 0.288) | 0.209 (0.169 to 0.262) |
| 50 × 300 | 4 | 0.272 (0.21 to 0.353) | 0.21 (0.173 to 0.26) | 0.19 (0.156 to 0.237) |
| 50 × 300 | 5 | 0.314 (0.248 to 0.4) | 0.221 (0.181 to 0.276) | 0.206 (0.167 to 0.257) |
| 50 × 300 | 6 | 0.359 (0.284 to 0.46) | 0.187 (0.153 to 0.233) | 0.179 (0.145 to 0.225) |
| 50 × 300 | 7 | 0.3 (0.231 to 0.389) | 0.169 (0.136 to 0.213) | 0.249 (0.206 to 0.31) **misses** |
| 50 × 300 | 8 | 0.376 (0.301 to 0.475) **misses** | 0.208 (0.17 to 0.265) | 0.198 (0.162 to 0.247) |
| 50 × 300 | 9 | 0.331 (0.266 to 0.421) | 0.189 (0.155 to 0.234) | 0.201 (0.164 to 0.251) |
| 50 × 300 | 10 | 0.319 (0.253 to 0.411) | 0.163 (0.134 to 0.205) | 0.219 (0.179 to 0.274) |

Every estimate and its interval, between-subject SDs {.data filter=""}

### Can I measure individual people?

Correlation of estimated with true values in a typical single study.
Labels: good from 0.9, adequate from 0.8, limited from 0.7.

|  | 20 × 30 | 50 × 30 | 20 × 100 | 50 × 100 | 20 × 300 | 50 × 300 |
|----|----|----|----|----|----|----|
| drift | **0.569**not recommended | **0.575**not recommended | **0.809**adequate | **0.794**limited | **0.91**good | **0.912**good |
| bound | **0.79**limited | **0.7999**limited | **0.937**good | **0.937**good | **0.969**good | **0.973**good |
| ndt | **0.88**adequate | **0.86**adequate | **0.946**good | **0.938**good | **0.973**good | **0.981**good |

Median correlation, by parameter and design {.matrix filter=""}

The labels hold for the between-subject SDs this plan simulates on the
link scale (drift 0.3, bound 0.2, ndt 0.2); a population that differs
less between subjects is measured less well by the same design. They are
reported and do not count for the verdict.

### Can I detect correlations between parameters?

Share of 10 simulated studies whose interval excludes zero. For a true
correlation of zero this is the false-positive rate, which should be
low. The shares are reported and do not count for the verdict.

|  | 20 × 30 | 50 × 30 | 20 × 100 | 50 × 100 | 20 × 300 | 50 × 300 |
|----|----|----|----|----|----|----|
| bound – drift | **0%**true r = 0.4 | **10%**true r = 0.4 | **20%**true r = 0.4 | **30%**true r = 0.4 | **30%**true r = 0.4 | **100%**true r = 0.4 |
| bound – ndt | **0%**false positives | **0%**false positives | **0%**false positives | **0%**false positives | **10%**false positives | **10%**false positives |
| drift – ndt | **0%**false positives | **0%**false positives | **0%**false positives | **0%**false positives | **0%**false positives | **10%**false positives |

Detection rate, by pair of parameters and design {.matrix filter=""}

### How the results change with the design

Each point summarises the data sets of one design.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Recovery by design (54 rows)

| Design | Estimate | Parameter | Data sets | Bias | Error (RMSE) | 95% coverage | Coverage, half | Interval width | r | r, lower limit | r, upper limit | Median r |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | Population means | drift | 10 | 0.0161 (0.0376) | 0.114 | 0.9 (0.118) | 0.6 (0.156) | 0.517 | – | – | – | – |
| 20 × 30 | Population means | bound | 10 | 0.0203 (0.0154) | 0.0505 | 1 (0.0874) | 0.6 (0.156) | 0.229 | – | – | – | – |
| 20 × 30 | Population means | ndt | 10 | -0.00525 (0.00406) | 0.0133 | 1 (0.0874) | 0.6 (0.156) | 0.0687 | – | – | – | – |
| 20 × 30 | Between-subject SDs | drift | 10 | 0.0286 (0.0362) | 0.112 | 1 (0.0874) | 0.7 (0.149) | 0.614 | – | – | – | – |
| 20 × 30 | Between-subject SDs | bound | 10 | -0.00983 (0.0156) | 0.0478 | 1 (0.0874) | 0.5 (0.158) | 0.22 | – | – | – | – |
| 20 × 30 | Between-subject SDs | ndt | 10 | -0.00266 (0.0202) | 0.0606 | 0.9 (0.118) | 0.5 (0.158) | 0.21 | – | – | – | – |
| 20 × 30 | Individual subjects | drift | 10 | – | 0.296 | 0.955 (0.103) | – | – | 0.585 | 0.478 | 0.676 | 0.569 |
| 20 × 30 | Individual subjects | bound | 10 | – | 0.132 | 0.885 (0.121) | – | – | 0.787 | 0.722 | 0.838 | 0.79 |
| 20 × 30 | Individual subjects | ndt | 10 | – | 0.0329 | 0.94 (0.107) | – | – | 0.862 | 0.818 | 0.896 | 0.88 |
| 50 × 30 | Population means | drift | 10 | 0.0242 (0.0327) | 0.101 | 1 (0.0874) | 0.2 (0.137) | 0.304 | – | – | – | – |
| 50 × 30 | Population means | bound | 10 | -0.00679 (0.00711) | 0.0224 | 1 (0.0874) | 0.6 (0.156) | 0.139 | – | – | – | – |
| 50 × 30 | Population means | ndt | 10 | 0.000468 (0.00316) | 0.00949 | 1 (0.0874) | 0.5 (0.158) | 0.0465 | – | – | – | – |
| 50 × 30 | Between-subject SDs | drift | 10 | -0.0286 (0.0356) | 0.111 | 1 (0.0874) | 0.3 (0.149) | 0.41 | – | – | – | – |
| 50 × 30 | Between-subject SDs | bound | 10 | -0.0058 (0.0093) | 0.0285 | 1 (0.0874) | 0.4 (0.156) | 0.13 | – | – | – | – |
| 50 × 30 | Between-subject SDs | ndt | 10 | 0.0262 (0.0122) | 0.0451 | 0.7 (0.149) | 0.4 (0.156) | 0.128 | – | – | – | – |
| 50 × 30 | Individual subjects | drift | 10 | – | 0.254 | 0.914 (0.114) | – | – | 0.579 | 0.516 | 0.636 | 0.575 |
| 50 × 30 | Individual subjects | bound | 10 | – | 0.122 | 0.934 (0.109) | – | – | 0.809 | 0.775 | 0.838 | 0.8 |
| 50 × 30 | Individual subjects | ndt | 10 | – | 0.0347 | 0.932 (0.11) | – | – | 0.864 | 0.839 | 0.885 | 0.86 |
| 20 × 100 | Population means | drift | 10 | 0.0541 (0.0226) | 0.0868 | 1 (0.0874) | 0.5 (0.158) | 0.382 | – | – | – | – |
| 20 × 100 | Population means | bound | 10 | 0.00839 (0.0124) | 0.0381 | 1 (0.0874) | 0.6 (0.156) | 0.208 | – | – | – | – |
| 20 × 100 | Population means | ndt | 10 | 0.00317 (0.0032) | 0.0101 | 1 (0.0874) | 0.6 (0.156) | 0.0628 | – | – | – | – |
| 20 × 100 | Between-subject SDs | drift | 10 | 0.0291 (0.0347) | 0.108 | 0.9 (0.118) | 0.4 (0.156) | 0.385 | – | – | – | – |
| 20 × 100 | Between-subject SDs | bound | 10 | 0.00825 (0.0128) | 0.0392 | 1 (0.0874) | 0.3 (0.149) | 0.168 | – | – | – | – |
| 20 × 100 | Between-subject SDs | ndt | 10 | 0.00998 (0.00684) | 0.0228 | 1 (0.0874) | 0.7 (0.149) | 0.172 | – | – | – | – |
| 20 × 100 | Individual subjects | drift | 10 | – | 0.197 | 0.945 (0.106) | – | – | 0.806 | 0.746 | 0.852 | 0.809 |
| 20 × 100 | Individual subjects | bound | 10 | – | 0.0811 | 0.935 (0.109) | – | – | 0.938 | 0.917 | 0.954 | 0.937 |
| 20 × 100 | Individual subjects | ndt | 10 | – | 0.0221 | 0.915 (0.114) | – | – | 0.945 | 0.927 | 0.959 | 0.946 |
| 50 × 100 | Population means | drift | 10 | 0.0306 (0.023) | 0.0756 | 0.8 (0.137) | 0.4 (0.156) | 0.225 | – | – | – | – |
| 50 × 100 | Population means | bound | 10 | 0.000559 (0.0146) | 0.0438 | 0.9 (0.118) | 0.4 (0.156) | 0.128 | – | – | – | – |
| 50 × 100 | Population means | ndt | 10 | -0.000651 (0.00287) | 0.00863 | 1 (0.0874) | 0.4 (0.156) | 0.0357 | – | – | – | – |
| 50 × 100 | Between-subject SDs | drift | 10 | 0.00623 (0.0121) | 0.0368 | 1 (0.0874) | 0.7 (0.149) | 0.214 | – | – | – | – |
| 50 × 100 | Between-subject SDs | bound | 10 | 0.00836 (0.0115) | 0.0354 | 0.8 (0.137) | 0.5 (0.158) | 0.0995 | – | – | – | – |
| 50 × 100 | Between-subject SDs | ndt | 10 | -0.0037 (0.00806) | 0.0245 | 0.9 (0.118) | 0.5 (0.158) | 0.0942 | – | – | – | – |
| 50 × 100 | Individual subjects | drift | 10 | – | 0.185 | 0.958 (0.102) | – | – | 0.785 | 0.747 | 0.817 | 0.794 |
| 50 × 100 | Individual subjects | bound | 10 | – | 0.0769 | 0.934 (0.109) | – | – | 0.939 | 0.927 | 0.949 | 0.937 |
| 50 × 100 | Individual subjects | ndt | 10 | – | 0.0221 | 0.93 (0.11) | – | – | 0.937 | 0.925 | 0.947 | 0.938 |
| 20 × 300 | Population means | drift | 10 | -0.0164 (0.0156) | 0.0495 | 1 (0.0874) | 0.7 (0.149) | 0.347 | – | – | – | – |
| 20 × 300 | Population means | bound | 10 | 0.00227 (0.0118) | 0.0354 | 1 (0.0874) | 0.7 (0.149) | 0.185 | – | – | – | – |
| 20 × 300 | Population means | ndt | 10 | -0.000473 (0.0048) | 0.0144 | 1 (0.0874) | 0.4 (0.156) | 0.0595 | – | – | – | – |
| 20 × 300 | Between-subject SDs | drift | 10 | 0.0521 (0.0187) | 0.0766 | 0.8 (0.137) | 0.6 (0.156) | 0.284 | – | – | – | – |
| 20 × 300 | Between-subject SDs | bound | 10 | -0.00475 (0.0116) | 0.0353 | 0.9 (0.118) | 0.7 (0.149) | 0.142 | – | – | – | – |
| 20 × 300 | Between-subject SDs | ndt | 10 | 0.0139 (0.0113) | 0.0366 | 0.9 (0.118) | 0.5 (0.158) | 0.156 | – | – | – | – |
| 20 × 300 | Individual subjects | drift | 10 | – | 0.143 | 0.91 (0.115) | – | – | 0.908 | 0.877 | 0.931 | 0.91 |
| 20 × 300 | Individual subjects | bound | 10 | – | 0.0484 | 0.94 (0.107) | – | – | 0.97 | 0.96 | 0.978 | 0.969 |
| 20 × 300 | Individual subjects | ndt | 10 | – | 0.014 | 0.94 (0.107) | – | – | 0.975 | 0.967 | 0.982 | 0.973 |
| 50 × 300 | Population means | drift | 10 | -0.00214 (0.0186) | 0.0557 | 0.9 (0.118) | 0.5 (0.158) | 0.196 | – | – | – | – |
| 50 × 300 | Population means | bound | 10 | -0.00269 (0.00934) | 0.0282 | 1 (0.0874) | 0.5 (0.158) | 0.113 | – | – | – | – |
| 50 × 300 | Population means | ndt | 10 | 0.00031 (0.00291) | 0.00874 | 1 (0.0874) | 0.4 (0.156) | 0.0352 | – | – | – | – |
| 50 × 300 | Between-subject SDs | drift | 10 | 0.0178 (0.00973) | 0.0342 | 0.9 (0.118) | 0.6 (0.156) | 0.156 | – | – | – | – |
| 50 × 300 | Between-subject SDs | bound | 10 | -0.0037 (0.00679) | 0.0207 | 1 (0.0874) | 0.5 (0.158) | 0.0853 | – | – | – | – |
| 50 × 300 | Between-subject SDs | ndt | 10 | 0.00434 (0.007) | 0.0214 | 0.9 (0.118) | 0.5 (0.158) | 0.0881 | – | – | – | – |
| 50 × 300 | Individual subjects | drift | 10 | – | 0.124 | 0.95 (0.105) | – | – | 0.912 | 0.895 | 0.926 | 0.912 |
| 50 × 300 | Individual subjects | bound | 10 | – | 0.0458 | 0.956 (0.103) | – | – | 0.975 | 0.97 | 0.979 | 0.973 |
| 50 × 300 | Individual subjects | ndt | 10 | – | 0.0122 | 0.97 (0.0983) | – | – | 0.982 | 0.978 | 0.985 | 0.981 |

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

8 of 10 passed, 2 failed, 3.67 s per fit

50 × 30

4 of 10 passed, 6 low ESS, 8.56 s per fit

20 × 100

9 of 10 passed, 1 low ESS, 4.6 s per fit

50 × 100

10 of 10 passed, 9.15 s per fit

20 × 300

10 of 10 passed, 6.3 s per fit

50 × 300

10 of 10 passed, 12.5 s per fit

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Convergence by design (6 rows)

| Design | Fits | Passed all checks | Pass rate | Largest Rhat | Smallest bulk ESS | Smallest tail ESS | Divergences | Seconds per fit | Failed | Low ESS only |
|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | 10 | 8 | 0.8 (0.137) | 1.01 | 623 | 299 | 63 | 3.67 | 2 | 0 |
| 50 × 30 | 10 | 4 | 0.4 (0.156) | 1.02 | 213 | 297 | 20 | 8.56 | 0 | 6 |
| 20 × 100 | 10 | 9 | 0.9 (0.118) | 1.02 | 324 | 652 | 5 | 4.6 | 0 | 1 |
| 50 × 100 | 10 | 10 | 1 (0.0874) | 1.03 | 416 | 637 | 0 | 9.15 | 0 | 0 |
| 20 × 300 | 10 | 10 | 1 (0.0874) | 1.01 | 713 | 1130 | 3 | 6.3 | 0 | 0 |
| 50 × 300 | 10 | 10 | 1 (0.0874) | 1.01 | 445 | 757 | 0 | 12.5 | 0 | 0 |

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
Correlations between parameters by design (18 rows)

| Design | Parameter | Data sets | True value | Mean estimate | Bias | Error (RMSE) | 95% coverage | Interval width | Mean z | Detection rate | False positives |
|----|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | bound – drift | 10 | 0.4 | 0.247 | -0.153 (0.048) | 0.21 | 1 (0.0874) | 1.27 | -0.527 (0.125) | 0 (0.0874) | – |
| 20 × 30 | bound – ndt | 10 | 0 | 0.0951 | 0.0951 (0.0473) | 0.171 | 1 (0.0874) | 1.17 | 0.317 (0.14) | – | 0 (0.0874) |
| 20 × 30 | drift – ndt | 10 | 0 | 0.0395 | 0.0395 (0.0557) | 0.172 | 1 (0.0874) | 1.27 | 0.126 (0.148) | – | 0 (0.0874) |
| 50 × 30 | bound – drift | 10 | 0.4 | 0.244 | -0.156 (0.0576) | 0.233 | 1 (0.0874) | 1.11 | -0.592 (0.241) | 0.1 (0.118) | – |
| 50 × 30 | bound – ndt | 10 | 0 | -0.0816 | -0.0816 (0.0563) | 0.188 | 1 (0.0874) | 0.764 | -0.433 (0.273) | – | 0 (0.0874) |
| 50 × 30 | drift – ndt | 10 | 0 | 0.09 | 0.09 (0.041) | 0.153 | 1 (0.0874) | 1.1 | 0.298 (0.154) | – | 0 (0.0874) |
| 20 × 100 | bound – drift | 10 | 0.4 | 0.255 | -0.145 (0.0626) | 0.237 | 1 (0.0874) | 0.987 | -0.601 (0.231) | 0.2 (0.137) | – |
| 20 × 100 | bound – ndt | 10 | 0 | -0.0488 | -0.0488 (0.0669) | 0.207 | 1 (0.0874) | 0.871 | -0.235 (0.288) | – | 0 (0.0874) |
| 20 × 100 | drift – ndt | 10 | 0 | 0.0808 | 0.0808 (0.0592) | 0.195 | 1 (0.0874) | 1 | 0.341 (0.231) | – | 0 (0.0874) |
| 50 × 100 | bound – drift | 10 | 0.4 | 0.315 | -0.0847 (0.0589) | 0.196 | 0.9 (0.118) | 0.664 | -0.487 (0.337) | 0.3 (0.149) | – |
| 50 × 100 | bound – ndt | 10 | 0 | 0.0673 | 0.0673 (0.0392) | 0.136 | 1 (0.0874) | 0.614 | 0.406 (0.242) | – | 0 (0.0874) |
| 50 × 100 | drift – ndt | 10 | 0 | -0.0232 | -0.0232 (0.052) | 0.158 | 1 (0.0874) | 0.704 | -0.124 (0.272) | – | 0 (0.0874) |
| 20 × 300 | bound – drift | 10 | 0.4 | 0.298 | -0.102 (0.0725) | 0.24 | 0.9 (0.118) | 0.797 | -0.47 (0.328) | 0.3 (0.149) | – |
| 20 × 300 | bound – ndt | 10 | 0 | -0.0347 | -0.0347 (0.0523) | 0.161 | 0.9 (0.118) | 0.81 | -0.181 (0.257) | – | 0.1 (0.118) |
| 20 × 300 | drift – ndt | 10 | 0 | 0.0247 | 0.0247 (0.0628) | 0.19 | 1 (0.0874) | 0.83 | 0.129 (0.293) | – | 0 (0.0874) |
| 50 × 300 | bound – drift | 10 | 0.4 | 0.432 | 0.0323 (0.024) | 0.0789 | 1 (0.0874) | 0.505 | 0.211 (0.182) | 1 (0.0874) | – |
| 50 × 300 | bound – ndt | 10 | 0 | 0.0065 | 0.0065 (0.0474) | 0.142 | 0.9 (0.118) | 0.556 | 0.0235 (0.342) | – | 0.1 (0.118) |
| 50 × 300 | drift – ndt | 10 | 0 | -0.0413 | -0.0413 (0.0502) | 0.156 | 0.9 (0.118) | 0.577 | -0.289 (0.337) | – | 0.1 (0.118) |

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

Detection rate `power`
:   share of fits whose interval excludes zero, for a true correlation
    other than zero

False positives `false_positive_rate`
:   share of fits whose interval excludes zero although the true
    correlation is zero

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Identifiability by design (36 rows)

| Design | Estimate | Parameter | Mean z | SD of z | Contraction |
|----|----|----|----|----|----|
| 20 × 30 | Population means | drift | 0.0824 (0.303) | 0.958 (0.226) | 1 |
| 20 × 30 | Population means | bound | 0.325 (0.266) | 0.84 (0.198) | 0.987 |
| 20 × 30 | Population means | ndt | -0.27 (0.243) | 0.77 (0.181) | 0.985 |
| 20 × 30 | Between-subject SDs | drift | 0.178 (0.217) | 0.687 (0.162) | 0.974 |
| 20 × 30 | Between-subject SDs | bound | -0.127 (0.29) | 0.918 (0.216) | 0.989 |
| 20 × 30 | Between-subject SDs | ndt | -0.116 (0.403) | 1.28 (0.301) | 0.987 |
| 50 × 30 | Population means | drift | 0.213 (0.421) | 1.33 (0.314) | 1 |
| 50 × 30 | Population means | bound | -0.213 (0.2) | 0.634 (0.149) | 0.995 |
| 50 × 30 | Population means | ndt | 0.0305 (0.266) | 0.841 (0.198) | 0.994 |
| 50 × 30 | Between-subject SDs | drift | -0.259 (0.347) | 1.1 (0.258) | 0.988 |
| 50 × 30 | Between-subject SDs | bound | -0.158 (0.281) | 0.888 (0.209) | 0.996 |
| 50 × 30 | Between-subject SDs | ndt | 0.773 (0.354) | 1.12 (0.264) | 0.995 |
| 20 × 100 | Population means | drift | 0.591 (0.231) | 0.732 (0.172) | 1 |
| 20 × 100 | Population means | bound | 0.168 (0.241) | 0.763 (0.18) | 0.989 |
| 20 × 100 | Population means | ndt | 0.198 (0.21) | 0.664 (0.156) | 0.989 |
| 20 × 100 | Between-subject SDs | drift | 0.3 (0.36) | 1.14 (0.268) | 0.99 |
| 20 × 100 | Between-subject SDs | bound | 0.179 (0.29) | 0.918 (0.216) | 0.993 |
| 20 × 100 | Between-subject SDs | ndt | 0.32 (0.173) | 0.547 (0.129) | 0.992 |
| 50 × 100 | Population means | drift | 0.513 (0.412) | 1.3 (0.307) | 1 |
| 50 × 100 | Population means | bound | -0.0554 (0.438) | 1.39 (0.327) | 0.996 |
| 50 × 100 | Population means | ndt | -0.111 (0.311) | 0.983 (0.232) | 0.996 |
| 50 × 100 | Between-subject SDs | drift | 0.146 (0.222) | 0.701 (0.165) | 0.997 |
| 50 × 100 | Between-subject SDs | bound | 0.244 (0.469) | 1.48 (0.349) | 0.998 |
| 50 × 100 | Between-subject SDs | ndt | -0.154 (0.358) | 1.13 (0.267) | 0.997 |
| 20 × 300 | Population means | drift | -0.202 (0.179) | 0.566 (0.133) | 1 |
| 20 × 300 | Population means | bound | -0.0347 (0.289) | 0.913 (0.215) | 0.991 |
| 20 × 300 | Population means | ndt | -0.0123 (0.301) | 0.953 (0.225) | 0.99 |
| 20 × 300 | Between-subject SDs | drift | 0.762 (0.226) | 0.715 (0.168) | 0.994 |
| 20 × 300 | Between-subject SDs | bound | -0.172 (0.394) | 1.25 (0.294) | 0.995 |
| 20 × 300 | Between-subject SDs | ndt | 0.372 (0.259) | 0.818 (0.193) | 0.993 |
| 50 × 300 | Population means | drift | -0.00827 (0.393) | 1.24 (0.293) | 1 |
| 50 × 300 | Population means | bound | -0.159 (0.317) | 1 (0.237) | 0.997 |
| 50 × 300 | Population means | ndt | 0.0422 (0.309) | 0.979 (0.231) | 0.996 |
| 50 × 300 | Between-subject SDs | drift | 0.466 (0.228) | 0.72 (0.17) | 0.998 |
| 50 × 300 | Between-subject SDs | bound | -0.18 (0.327) | 1.03 (0.243) | 0.998 |
| 50 × 300 | Between-subject SDs | ndt | 0.178 (0.3) | 0.948 (0.224) | 0.998 |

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
:   ezdm

Plan version
:   0.2.0

Plan hash
:   b9cd08633270ff94e80e98b4975c6013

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
| drift     | 1.5             | 0.3                |
| bound     | 0               | 0.2                |
| ndt       | -1.2            | 0.2                |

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

| Prior            | Class     | Parameter (dpar) |
|------------------|-----------|------------------|
| `normal(0, 2)`   | Intercept | drift            |
| `normal(0, 0.5)` | sd        | drift            |
| `normal(0, 0.3)` | sd        | bound            |
| `normal(0, 0.3)` | sd        | ndt              |

Prior of the calibration {.data}

Under bmm’s default priors, a cauchy(0, 1) drift intercept and
exponential SD priors, 2 of 8 calibration fits failed the card’s
convergence criterion (Rhat up to 2.13) and 4 had divergences (up to
109), at parameter draws such as a drift of -31 and an SD of 2.03 on log
bound (measured 2026-10-27). The calibration runs under a normal drift
intercept and half-normal SDs, scaled so that the entry’s SDs sit near
the prior medians and those values get negligible prior mass; the bound
and non-decision time intercepts keep bmm’s priors.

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
:   2026-10-28 17:27:07 UTC

Seconds
:   306

### Seconds per check

Run record
:   306

Prior predictive check
:   1.44

Simulation-based calibration
:   304

Parameter recovery
:   538, read from an earlier run

Computation
:   0.0114, read from an earlier run

Identifiability
:   0.11, read from an earlier run

Individual differences
:   0.0128, read from an earlier run

Data requirements
:   0.122, read from an earlier run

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

The stored headline of this result: validated at plan 0.2.0 (hash
b9cd0863).

The run was made with bmmtools 0.3.0 and is judged here by bmmtools
0.3.1.9000. Criteria that the plan does not set, and the way each
criterion is computed, are those of the judging version, so a verdict
can differ from the one given when the run was made.

Reported without counting for the verdict, by default: Prior predictive
check, Identifiability, Data requirements.

The verdicts of such a check are listed; one that fails here does not
withhold “validated”, but the check still has to run for the card to be
complete.

Wagenmakers, E.-J., Van Der Maas, H. L. J., & Grasman, R. P. P. P.
(2007). An EZ-diffusion model for response time and accuracy.
Psychonomic Bulletin & Review, 14(1), 3-22.
https://doi.org/10.3758/BF03194023

Chávez De la Peña, A. F., & Vandekerckhove, J. (2025). An EZ Bayesian
hierarchical drift diffusion model for response time and accuracy.
Psychonomic Bulletin & Review, 32(6), 3067-3087.
https://doi.org/10.3758/s13423-025-02729-y
