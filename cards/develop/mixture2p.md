## Checks at a glance

Every data set here was simulated from known values. The card shows
whether the model returns them, not whether it describes people.

### Count for the verdict (4)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Is
the stated uncertainty right?Simulation-based
calibrationPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Parameters outside the expected range | 0 of 4 | none | Passed |
| Fits with a failed convergence check0 of 100 fits flagged; the criterion allows up to 0.05 (5 of 100) | 0% | at most 5% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- no ranked variable outside SBC's 95% simultaneous ECDF bandvalue 0;
  met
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

##### kappa, population mean inside the range

##### thetat, population mean inside the range

##### kappa, between-subject SD inside the range

##### thetat, between-subject SD inside the range

The plan's design and sampler for this check: 20 subjects, 50 trials,
100 simulated data sets, 4 chains, 1000 iterations, seed 2028.

It runs under [bmm's default priors](#how-prior).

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
| kappa, between-subject SD `sd_id__kappa_Intercept`   | inside         |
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

Stage “Implementation (SBC)” of the run, ran in 6330 seconds, read from
an earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the fits return the true values?Parameter
recoveryPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Intervals that contain the true value: population means | 95% | not reliably below 95% | Passed |
| Intervals that contain the true value: between-subject SDs | 96.7% | not reliably below 95% | Passed |
| Largest average error, in posterior SDs (100 trials and more) | 0.351 | at most 0.5 | Passed |
| Intervals that contain the true value: individual subjects | 93.7% | at least 90% | Passed |
| Simulated data sets per design | 10 | at least 10 | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- 95% interval coverage of every population parameter, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of parametersvalue 0.95; met
- 95% interval coverage of every between-subject SD, pooled across
  designs, not below 0.95 by a one-sided binomial test at 0.05 divided
  by the number of SDsvalue 0.967; met
- mean z-score within +/-0.5 for every population parameter over the
  fits at 100 trials and abovevalue 0.351; met
- subject-level 95% interval coverage of at least 0.9 for every
  subject-varying parameter, the mean over all fits of each fit's
  sharevalue 0.937; met
- at least 10 replications per designvalue 10; met

| Kind of estimate    | Parameter | Mean z         |
|---------------------|-----------|----------------|
| Population means    | kappa     | 0.184 (0.115)  |
| Population means    | thetat    | -0.351 (0.148) |
| Between-subject SDs | kappa     | 0.0107 (0.147) |
| Between-subject SDs | thetat    | 0.0257 (0.13)  |

Parameter recovery, designs from 100 trials, by kind of estimate and
parameter. Values in brackets are Monte Carlo standard errors. {.data}

| Parameter | 95% coverage    |
|-----------|-----------------|
| kappa     | 0.937 (0.00849) |
| thetat    | 0.947 (0.00659) |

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

Stage “Recovery” of the run, ran in 1.78 seconds.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Does
the sampler work
reliably?ComputationPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Fits within the Rhat and divergence limits (100 trials and more)40 of 40 fits at 100 trials and above pass | 100% | at least 95% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- at least 0.95 of the recovery fits at 100 trials and above have a
  largest Rhat of at most 1.05 and at most 10 divergent transitions; the
  effective sample size is reported, not judgedvalue 1; met; 40 of 40
  fits at 100 trials and above pass

Computation, all designs. Values in brackets are Monte Carlo standard
errors.

Fits
:   60

Passed all checks
:   60

Pass rate
:   1 (0.0163)

Largest Rhat
:   1.01

Smallest bulk ESS
:   553

Smallest tail ESS
:   1100

Divergences
:   0

Seconds per fit
:   244

Failed
:   0

Low ESS only
:   0

Computation, designs from 100 trials. Values in brackets are Monte Carlo
standard errors.

Failed
:   0

Low ESS only
:   0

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

Stage “Computation” of the run, ran in 0.0127 seconds.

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

Stage “Individual differences” of the run, ran in 0.0046 seconds.

### Reported, do not change the verdict (3)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the priors produce plausible data?Prior predictive
checkPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Simulated data at the floor or ceiling of the scale | 0% | at most 10% | Passed |

Criteria of this check {.criteria role="table"}

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- largest floor or ceiling rate of the prior predictive draws under
  bmm's default priors at most 0.1value 0; met

The plan's design and sampler for this check: 20 subjects, 50 trials,
500 draws, 2 chains, 1000 iterations, seed 2027.

The verdict is judged on the draws under bmm's default priors.

Prior predictive check, bmm's default priors, y. Values in brackets are
Monte Carlo standard errors.

At the floor
:   0 (0.00199)

At the ceiling
:   0 (0.00199)

Median
:   -0.00168

Upper tenth
:   1.99

Upper twentieth
:   2.56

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

Stage “Prior predictive” of the run, ran in 22.8 seconds, read from an
earlier run.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik01IDEyLjVsNC41IDQuNUwxOSA3LjUiIC8+PC9zdmc+)Do
the data determine the
parameters?IdentifiabilityPassed![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| How much the data narrow the prior (largest design, 50 × 300) | 0.997 | above 0 | Passed |
| Largest average error, in posterior SDs (largest design, 50 × 300) | 0.378 | at most 2 | Passed |

Criteria of this check {.criteria role="table"}

Where a criterion covers several parameters or correlations, the result
is that of the one furthest from what is needed.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Exact
wording of the criteria

- contraction above 0 for every population parameter at the largest
  design (50 x 300)value 0.997; met
- mean z-score within +/-2 for every population parameter at the largest
  design (50 x 300)value 0.378; met

The numbers of each design are under [More results](#more).

Reported without counting for the verdict, by default.

Stage “Identifiability” of the run, ran in 0.0556 seconds.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIyMCIgaGVpZ2h0PSIyMCIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik03IDEyaDEwIiAvPjwvc3ZnPg==)How
many trials does a study need?Data requirements300
trials![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

| Criterion | Result | Needed | Verdict |
|----|----|----|----|
| Trials per person from which the lower limit of r is at least 0.8 (50 subjects) | 300 | reached in the grid | Passed |
| Intervals that contain the true value: population means | 95% | not reliably below 95% | Passed |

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
  by the number of parameters (the recovery stage's test)value 0.95; met

The read-off at a lower limit of 0.8 is a convention, not a finding; the
other columns show how the answer moves with the bar. The row “all” is
the largest read-off over the parameters, and a dash means the grid does
not reach the bar.

| Parameter | Trials for r of 0.7 | Trials for r of 0.8 | Trials for r of 0.9 |
|-----------|---------------------|---------------------|---------------------|
| kappa     | 100                 | 300                 | 300                 |
| thetat    | 30                  | 100                 | 300                 |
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

Stage “Data requirements” of the run, ran in 0.0762 seconds.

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

**Not run**: the run by bmmtools 0.3.1 had no such stage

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

#### kappa true value 20.1, contained in 59 of 60 intervals (all designs)

#### thetat true value 0.8, contained in 57 of 60 intervals (all designs)

**Between-subject SDs**

#### kappa true value 0.3, contained in 59 of 60 intervals (all designs)

#### thetat true value 0.6, contained in 58 of 60 intervals (all designs)

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Every estimate and its interval (120 rows)

| Design | Data set | kappa | thetat |
|----|----|----|----|
| 20 × 30 | 1 | 16.2 (12.8 to 20.2) | 0.885 (0.849 to 0.916) **misses** |
| 20 × 30 | 2 | 24 (19.9 to 28.3) | 0.77 (0.692 to 0.841) |
| 20 × 30 | 3 | 20.3 (16.5 to 24.8) | 0.765 (0.704 to 0.825) |
| 20 × 30 | 4 | 20.5 (16.7 to 25.2) | 0.831 (0.768 to 0.885) |
| 20 × 30 | 5 | 19.9 (16 to 24.7) | 0.764 (0.682 to 0.831) |
| 20 × 30 | 6 | 19.3 (15.8 to 23.3) | 0.771 (0.679 to 0.848) |
| 20 × 30 | 7 | 19.5 (15.7 to 23.7) | 0.802 (0.748 to 0.851) |
| 20 × 30 | 8 | 18.6 (13.8 to 25.4) | 0.756 (0.663 to 0.837) |
| 20 × 30 | 9 | 21.3 (17.5 to 25.5) | 0.748 (0.676 to 0.814) |
| 20 × 30 | 10 | 21.4 (17.4 to 26.3) | 0.745 (0.681 to 0.807) |
| 50 × 30 | 1 | 22.6 (20 to 25.4) | 0.789 (0.746 to 0.827) |
| 50 × 30 | 2 | 21.7 (18.8 to 25.3) | 0.778 (0.736 to 0.818) |
| 50 × 30 | 3 | 22.2 (19.5 to 25.3) | 0.797 (0.76 to 0.833) |
| 50 × 30 | 4 | 19.4 (17.3 to 21.7) | 0.809 (0.775 to 0.843) |
| 50 × 30 | 5 | 21.4 (19.1 to 24.1) | 0.779 (0.73 to 0.824) |
| 50 × 30 | 6 | 17.6 (15.6 to 20) **misses** | 0.8 (0.748 to 0.846) |
| 50 × 30 | 7 | 19.8 (17.6 to 22.2) | 0.795 (0.765 to 0.826) |
| 50 × 30 | 8 | 18.1 (15.8 to 20.8) | 0.796 (0.758 to 0.833) |
| 50 × 30 | 9 | 19.8 (17.2 to 22.7) | 0.806 (0.766 to 0.842) |
| 50 × 30 | 10 | 20.5 (17.9 to 23.4) | 0.797 (0.765 to 0.828) |
| 20 × 100 | 1 | 20.4 (16.6 to 24.6) | 0.826 (0.76 to 0.875) |
| 20 × 100 | 2 | 20.3 (16.6 to 24.4) | 0.78 (0.733 to 0.824) |
| 20 × 100 | 3 | 19.5 (16.1 to 23.5) | 0.774 (0.709 to 0.826) |
| 20 × 100 | 4 | 20.4 (17.7 to 23.3) | 0.822 (0.772 to 0.865) |
| 20 × 100 | 5 | 21 (17.5 to 25.1) | 0.777 (0.714 to 0.832) |
| 20 × 100 | 6 | 19.7 (15.9 to 24.2) | 0.81 (0.756 to 0.856) |
| 20 × 100 | 7 | 21.3 (18.1 to 25) | 0.81 (0.751 to 0.856) |
| 20 × 100 | 8 | 19.4 (16.5 to 22.6) | 0.809 (0.771 to 0.845) |
| 20 × 100 | 9 | 21.6 (18.4 to 25.5) | 0.803 (0.75 to 0.849) |
| 20 × 100 | 10 | 21.5 (18.8 to 24.4) | 0.816 (0.77 to 0.857) |
| 50 × 100 | 1 | 21.2 (19.3 to 23.2) | 0.745 (0.711 to 0.776) **misses** |
| 50 × 100 | 2 | 20.3 (18.6 to 22.2) | 0.8 (0.767 to 0.831) |
| 50 × 100 | 3 | 21 (19.1 to 23.1) | 0.794 (0.755 to 0.831) |
| 50 × 100 | 4 | 20.6 (18.7 to 22.8) | 0.799 (0.767 to 0.83) |
| 50 × 100 | 5 | 20.7 (19 to 22.4) | 0.803 (0.775 to 0.829) |
| 50 × 100 | 6 | 20.3 (18.2 to 22.8) | 0.798 (0.767 to 0.828) |
| 50 × 100 | 7 | 19.4 (17.3 to 21.7) | 0.778 (0.746 to 0.807) |
| 50 × 100 | 8 | 20.2 (18.2 to 22.6) | 0.79 (0.762 to 0.816) |
| 50 × 100 | 9 | 20.3 (18.5 to 22.4) | 0.795 (0.763 to 0.825) |
| 50 × 100 | 10 | 19.6 (17.7 to 21.7) | 0.794 (0.763 to 0.821) |
| 20 × 300 | 1 | 21.4 (17.9 to 25.5) | 0.792 (0.72 to 0.846) |
| 20 × 300 | 2 | 20.9 (18.1 to 24.1) | 0.789 (0.735 to 0.834) |
| 20 × 300 | 3 | 21 (18.2 to 24.1) | 0.819 (0.757 to 0.864) |
| 20 × 300 | 4 | 17.6 (14.9 to 20.6) | 0.773 (0.729 to 0.809) |
| 20 × 300 | 5 | 19.5 (17.4 to 21.8) | 0.823 (0.778 to 0.864) |
| 20 × 300 | 6 | 22 (18.7 to 25.8) | 0.806 (0.747 to 0.856) |
| 20 × 300 | 7 | 19.1 (16.8 to 21.6) | 0.759 (0.709 to 0.803) |
| 20 × 300 | 8 | 19.8 (17.1 to 22.8) | 0.789 (0.737 to 0.832) |
| 20 × 300 | 9 | 17.9 (15.7 to 20.5) | 0.763 (0.721 to 0.7998) **misses** |
| 20 × 300 | 10 | 19.7 (17 to 22.9) | 0.758 (0.706 to 0.802) |
| 50 × 300 | 1 | 19.1 (17.2 to 21.2) | 0.802 (0.774 to 0.828) |
| 50 × 300 | 2 | 20.8 (19.3 to 22.2) | 0.797 (0.767 to 0.824) |
| 50 × 300 | 3 | 19.4 (17.6 to 21.2) | 0.785 (0.754 to 0.815) |
| 50 × 300 | 4 | 20.6 (18.8 to 22.6) | 0.801 (0.772 to 0.826) |
| 50 × 300 | 5 | 21.2 (18.9 to 23.5) | 0.778 (0.74 to 0.81) |
| 50 × 300 | 6 | 21.2 (19.1 to 23.4) | 0.801 (0.773 to 0.828) |
| 50 × 300 | 7 | 20.3 (18.5 to 22.4) | 0.803 (0.775 to 0.829) |
| 50 × 300 | 8 | 21 (19.3 to 22.8) | 0.798 (0.769 to 0.826) |
| 50 × 300 | 9 | 20.2 (18.5 to 22) | 0.8 (0.767 to 0.827) |
| 50 × 300 | 10 | 20.7 (18.8 to 22.7) | 0.8 (0.771 to 0.827) |

Every estimate and its interval, population means {.data filter=""}

| Design | Data set | kappa | thetat |
|----|----|----|----|
| 20 × 30 | 1 | 0.372 (0.171 to 0.63) | 0.2 (0.00981 to 0.68) |
| 20 × 30 | 2 | 0.103 (0.00528 to 0.333) | 0.767 (0.416 to 1.26) |
| 20 × 30 | 3 | 0.282 (0.0652 to 0.519) | 0.511 (0.133 to 0.928) |
| 20 × 30 | 4 | 0.272 (0.0318 to 0.525) | 0.687 (0.33 to 1.17) |
| 20 × 30 | 5 | 0.226 (0.0112 to 0.541) | 0.725 (0.403 to 1.2) |
| 20 × 30 | 6 | 0.187 (0.0106 to 0.476) | 0.897 (0.521 to 1.5) |
| 20 × 30 | 7 | 0.285 (0.0405 to 0.565) | 0.412 (0.0452 to 0.888) |
| 20 × 30 | 8 | 0.491 (0.214 to 0.86) | 0.867 (0.505 to 1.42) |
| 20 × 30 | 9 | 0.113 (0.00466 to 0.361) | 0.604 (0.271 to 1.05) |
| 20 × 30 | 10 | 0.194 (0.00905 to 0.508) | 0.512 (0.145 to 0.93) |
| 50 × 30 | 1 | 0.21 (0.0227 to 0.38) | 0.65 (0.441 to 0.916) |
| 50 × 30 | 2 | 0.359 (0.218 to 0.524) | 0.627 (0.41 to 0.881) |
| 50 × 30 | 3 | 0.235 (0.0311 to 0.401) | 0.58 (0.37 to 0.844) |
| 50 × 30 | 4 | 0.199 (0.0183 to 0.353) | 0.513 (0.255 to 0.788) |
| 50 × 30 | 5 | 0.144 (0.00914 to 0.325) | 0.766 (0.541 to 1.06) |
| 50 × 30 | 6 | 0.242 (0.0499 to 0.406) | 0.903 (0.656 to 1.21) **misses** |
| 50 × 30 | 7 | 0.188 (0.0157 to 0.353) | 0.4 (0.0935 to 0.651) |
| 50 × 30 | 8 | 0.289 (0.137 to 0.45) | 0.584 (0.334 to 0.862) |
| 50 × 30 | 9 | 0.323 (0.181 to 0.478) | 0.633 (0.423 to 0.898) |
| 50 × 30 | 10 | 0.334 (0.187 to 0.5) | 0.397 (0.107 to 0.669) |
| 20 × 100 | 1 | 0.378 (0.247 to 0.594) | 0.767 (0.518 to 1.17) |
| 20 × 100 | 2 | 0.351 (0.217 to 0.556) | 0.509 (0.314 to 0.817) |
| 20 × 100 | 3 | 0.352 (0.223 to 0.547) | 0.704 (0.474 to 1.06) |
| 20 × 100 | 4 | 0.231 (0.103 to 0.394) | 0.6 (0.391 to 0.95) |
| 20 × 100 | 5 | 0.348 (0.222 to 0.54) | 0.689 (0.469 to 1.06) |
| 20 × 100 | 6 | 0.403 (0.268 to 0.615) | 0.632 (0.42 to 0.961) |
| 20 × 100 | 7 | 0.287 (0.165 to 0.471) | 0.684 (0.466 to 1.03) |
| 20 × 100 | 8 | 0.275 (0.151 to 0.454) | 0.42 (0.206 to 0.71) |
| 20 × 100 | 9 | 0.301 (0.183 to 0.478) | 0.607 (0.395 to 0.954) |
| 20 × 100 | 10 | 0.219 (0.0862 to 0.378) | 0.564 (0.363 to 0.876) |
| 50 × 100 | 1 | 0.246 (0.169 to 0.339) | 0.516 (0.391 to 0.679) |
| 50 × 100 | 2 | 0.247 (0.172 to 0.337) | 0.641 (0.496 to 0.828) |
| 50 × 100 | 3 | 0.283 (0.209 to 0.38) | 0.782 (0.62 to 0.998) **misses** |
| 50 × 100 | 4 | 0.299 (0.22 to 0.399) | 0.598 (0.462 to 0.777) |
| 50 × 100 | 5 | 0.206 (0.132 to 0.295) **misses** | 0.527 (0.403 to 0.692) |
| 50 × 100 | 6 | 0.348 (0.267 to 0.452) | 0.577 (0.446 to 0.762) |
| 50 × 100 | 7 | 0.337 (0.253 to 0.444) | 0.544 (0.415 to 0.712) |
| 50 × 100 | 8 | 0.329 (0.249 to 0.437) | 0.503 (0.383 to 0.666) |
| 50 × 100 | 9 | 0.265 (0.188 to 0.36) | 0.597 (0.463 to 0.772) |
| 50 × 100 | 10 | 0.293 (0.215 to 0.392) | 0.546 (0.419 to 0.715) |
| 20 × 300 | 1 | 0.37 (0.262 to 0.553) | 0.807 (0.59 to 1.17) |
| 20 × 300 | 2 | 0.292 (0.205 to 0.436) | 0.619 (0.443 to 0.922) |
| 20 × 300 | 3 | 0.285 (0.199 to 0.439) | 0.778 (0.56 to 1.13) |
| 20 × 300 | 4 | 0.349 (0.247 to 0.522) | 0.462 (0.325 to 0.697) |
| 20 × 300 | 5 | 0.223 (0.148 to 0.334) | 0.634 (0.45 to 0.938) |
| 20 × 300 | 6 | 0.326 (0.227 to 0.481) | 0.739 (0.534 to 1.08) |
| 20 × 300 | 7 | 0.242 (0.157 to 0.376) | 0.531 (0.383 to 0.784) |
| 20 × 300 | 8 | 0.297 (0.205 to 0.454) | 0.605 (0.434 to 0.893) |
| 20 × 300 | 9 | 0.264 (0.18 to 0.398) | 0.448 (0.31 to 0.673) |
| 20 × 300 | 10 | 0.298 (0.208 to 0.447) | 0.512 (0.367 to 0.756) |
| 50 × 300 | 1 | 0.343 (0.276 to 0.436) | 0.588 (0.474 to 0.747) |
| 50 × 300 | 2 | 0.233 (0.182 to 0.303) | 0.595 (0.486 to 0.748) |
| 50 × 300 | 3 | 0.305 (0.244 to 0.388) | 0.589 (0.475 to 0.749) |
| 50 × 300 | 4 | 0.299 (0.239 to 0.379) | 0.56 (0.451 to 0.713) |
| 50 × 300 | 5 | 0.362 (0.292 to 0.453) | 0.685 (0.562 to 0.863) |
| 50 × 300 | 6 | 0.334 (0.268 to 0.424) | 0.572 (0.457 to 0.718) |
| 50 × 300 | 7 | 0.335 (0.27 to 0.421) | 0.596 (0.484 to 0.753) |
| 50 × 300 | 8 | 0.269 (0.213 to 0.339) | 0.591 (0.478 to 0.746) |
| 50 × 300 | 9 | 0.279 (0.224 to 0.357) | 0.631 (0.514 to 0.788) |
| 50 × 300 | 10 | 0.32 (0.255 to 0.407) | 0.594 (0.482 to 0.749) |

Every estimate and its interval, between-subject SDs {.data filter=""}

### Can I measure individual people?

Correlation of estimated with true values in a typical single study.
Labels: good from 0.9, adequate from 0.8, limited from 0.7.

|  | 20 × 30 | 50 × 30 | 20 × 100 | 50 × 100 | 20 × 300 | 50 × 300 |
|----|----|----|----|----|----|----|
| kappa | **0.661**not recommended | **0.605**not recommended | **0.829**adequate | **0.807**adequate | **0.926**good | **0.945**good |
| thetat | **0.792**limited | **0.772**limited | **0.899**adequate | **0.899**adequate | **0.965**good | **0.963**good |

Median correlation, by parameter and design {.matrix filter=""}

The labels hold for the between-subject SDs this plan simulates on the
link scale (kappa 0.3, thetat 0.6); a population that differs less
between subjects is measured less well by the same design. They are
reported and do not count for the verdict.

### Can I detect correlations between parameters?

Share of 10 simulated studies whose interval excludes zero. For a true
correlation of zero this is the false-positive rate, which should be
low. The shares are reported and do not count for the verdict.

|  | 20 × 30 | 50 × 30 | 20 × 100 | 50 × 100 | 20 × 300 | 50 × 300 |
|----|----|----|----|----|----|----|
| kappa – thetat | **0%**false positives | **0%**false positives | **0%**false positives | **10%**false positives | **10%**false positives | **0%**false positives |

Detection rate, by pair of parameters and design {.matrix filter=""}

### How the results change with the design

Each point summarises the data sets of one design.

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Recovery by design (36 rows)

| Design | Estimate | Parameter | Data sets | Bias | Error (RMSE) | 95% coverage | Coverage, half | Interval width | r | r, lower limit | r, upper limit | Median r |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | Population means | kappa | 10 | 0.00628 (0.643) | 1.93 | 1 (0.0874) | 0.8 (0.137) | 8.52 | – | – | – | – |
| 20 × 30 | Population means | thetat | 10 | -0.0163 (0.0139) | 0.0448 | 0.9 (0.118) | 0.1 (0.118) | 0.131 | – | – | – | – |
| 20 × 30 | Between-subject SDs | kappa | 10 | -0.0474 (0.0371) | 0.121 | 1 (0.0874) | 0.4 (0.156) | 0.476 | – | – | – | – |
| 20 × 30 | Between-subject SDs | thetat | 10 | 0.0182 (0.0682) | 0.205 | 1 (0.0874) | 0.4 (0.156) | 0.826 | – | – | – | – |
| 20 × 30 | Individual subjects | kappa | 10 | – | 5.51 | 0.93 (0.11) | – | – | 0.621 | 0.52 | 0.705 | 0.661 |
| 20 × 30 | Individual subjects | thetat | 10 | – | 0.0723 | 0.925 (0.112) | – | – | 0.794 | 0.731 | 0.843 | 0.792 |
| 50 × 30 | Population means | kappa | 10 | 0.234 (0.534) | 1.62 | 0.9 (0.118) | 0.4 (0.156) | 5.22 | – | – | – | – |
| 50 × 30 | Population means | thetat | 10 | -0.00545 (0.00321) | 0.0111 | 1 (0.0874) | 0.8 (0.137) | 0.0771 | – | – | – | – |
| 50 × 30 | Between-subject SDs | kappa | 10 | -0.0477 (0.0224) | 0.0825 | 1 (0.0874) | 0.3 (0.149) | 0.33 | – | – | – | – |
| 50 × 30 | Between-subject SDs | thetat | 10 | 0.0054 (0.0486) | 0.146 | 0.9 (0.118) | 0.6 (0.156) | 0.515 | – | – | – | – |
| 50 × 30 | Individual subjects | kappa | 10 | – | 5.55 | 0.924 (0.112) | – | – | 0.589 | 0.527 | 0.645 | 0.605 |
| 50 × 30 | Individual subjects | thetat | 10 | – | 0.0629 | 0.966 (0.0996) | – | – | 0.765 | 0.725 | 0.8 | 0.772 |
| 20 × 100 | Population means | kappa | 10 | 0.435 (0.259) | 0.889 | 1 (0.0874) | 0.7 (0.149) | 7.04 | – | – | – | – |
| 20 × 100 | Population means | thetat | 10 | 0.00269 (0.00597) | 0.0181 | 1 (0.0874) | 0.4 (0.156) | 0.1 | – | – | – | – |
| 20 × 100 | Between-subject SDs | kappa | 10 | 0.0145 (0.0195) | 0.0602 | 1 (0.0874) | 0.5 (0.158) | 0.316 | – | – | – | – |
| 20 × 100 | Between-subject SDs | thetat | 10 | 0.0176 (0.0323) | 0.0985 | 1 (0.0874) | 0.5 (0.158) | 0.557 | – | – | – | – |
| 20 × 100 | Individual subjects | kappa | 10 | – | 4.24 | 0.925 (0.112) | – | – | 0.831 | 0.778 | 0.872 | 0.829 |
| 20 × 100 | Individual subjects | thetat | 10 | – | 0.0448 | 0.945 (0.106) | – | – | 0.911 | 0.882 | 0.933 | 0.899 |
| 50 × 100 | Population means | kappa | 10 | 0.286 (0.174) | 0.595 | 1 (0.0874) | 0.7 (0.149) | 4.01 | – | – | – | – |
| 50 × 100 | Population means | thetat | 10 | -0.0103 (0.00543) | 0.0193 | 0.9 (0.118) | 0.7 (0.149) | 0.0619 | – | – | – | – |
| 50 × 100 | Between-subject SDs | kappa | 10 | -0.0148 (0.0143) | 0.0455 | 0.9 (0.118) | 0.4 (0.156) | 0.176 | – | – | – | – |
| 50 × 100 | Between-subject SDs | thetat | 10 | -0.017 (0.0259) | 0.0794 | 0.9 (0.118) | 0.4 (0.156) | 0.31 | – | – | – | – |
| 50 × 100 | Individual subjects | kappa | 10 | – | 3.92 | 0.938 (0.108) | – | – | 0.799 | 0.764 | 0.83 | 0.807 |
| 50 × 100 | Individual subjects | thetat | 10 | – | 0.0435 | 0.944 (0.106) | – | – | 0.9 | 0.881 | 0.916 | 0.899 |
| 20 × 300 | Population means | kappa | 10 | -0.191 (0.462) | 1.4 | 1 (0.0874) | 0.5 (0.158) | 5.79 | – | – | – | – |
| 20 × 300 | Population means | thetat | 10 | -0.0129 (0.00753) | 0.026 | 0.9 (0.118) | 0.5 (0.158) | 0.097 | – | – | – | – |
| 20 × 300 | Between-subject SDs | kappa | 10 | -0.00556 (0.0144) | 0.0436 | 1 (0.0874) | 0.6 (0.156) | 0.24 | – | – | – | – |
| 20 × 300 | Between-subject SDs | thetat | 10 | 0.0135 (0.0406) | 0.123 | 1 (0.0874) | 0.4 (0.156) | 0.465 | – | – | – | – |
| 20 × 300 | Individual subjects | kappa | 10 | – | 2.5 | 0.955 (0.103) | – | – | 0.926 | 0.901 | 0.945 | 0.926 |
| 20 × 300 | Individual subjects | thetat | 10 | – | 0.028 | 0.96 (0.102) | – | – | 0.966 | 0.954 | 0.974 | 0.965 |
| 50 × 300 | Population means | kappa | 10 | 0.366 (0.232) | 0.786 | 1 (0.0874) | 0.4 (0.156) | 3.79 | – | – | – | – |
| 50 × 300 | Population means | thetat | 10 | -0.00354 (0.00264) | 0.00868 | 1 (0.0874) | 0.8 (0.137) | 0.0577 | – | – | – | – |
| 50 × 300 | Between-subject SDs | kappa | 10 | 0.00783 (0.0123) | 0.0378 | 1 (0.0874) | 0.4 (0.156) | 0.144 | – | – | – | – |
| 50 × 300 | Between-subject SDs | thetat | 10 | 0.000209 (0.011) | 0.0329 | 1 (0.0874) | 0.9 (0.118) | 0.271 | – | – | – | – |
| 50 × 300 | Individual subjects | kappa | 10 | – | 2.25 | 0.95 (0.105) | – | – | 0.946 | 0.935 | 0.954 | 0.945 |
| 50 × 300 | Individual subjects | thetat | 10 | – | 0.0266 | 0.94 (0.107) | – | – | 0.963 | 0.956 | 0.969 | 0.963 |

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

10 of 10 passed, 50.7 s per fit

50 × 30

10 of 10 passed, 110 s per fit

20 × 100

10 of 10 passed, 137 s per fit

50 × 100

10 of 10 passed, 364 s per fit

20 × 300

10 of 10 passed, 625 s per fit

50 × 300

10 of 10 passed, 1460 s per fit

![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)Table:
Convergence by design (6 rows)

| Design | Fits | Passed all checks | Pass rate | Largest Rhat | Smallest bulk ESS | Smallest tail ESS | Divergences | Seconds per fit | Failed | Low ESS only |
|----|----|----|----|----|----|----|----|----|----|----|
| 20 × 30 | 10 | 10 | 1 (0.0874) | 1.01 | 833 | 1320 | 0 | 50.7 | 0 | 0 |
| 50 × 30 | 10 | 10 | 1 (0.0874) | 1.01 | 553 | 1100 | 0 | 110 | 0 | 0 |
| 20 × 100 | 10 | 10 | 1 (0.0874) | 1 | 1590 | 2550 | 0 | 137 | 0 | 0 |
| 50 × 100 | 10 | 10 | 1 (0.0874) | 1.01 | 857 | 1790 | 0 | 364 | 0 | 0 |
| 20 × 300 | 10 | 10 | 1 (0.0874) | 1 | 1440 | 2330 | 0 | 625 | 0 | 0 |
| 50 × 300 | 10 | 10 | 1 (0.0874) | 1.01 | 631 | 1410 | 0 | 1460 | 0 | 0 |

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
| 20 × 30 | kappa – thetat | 10 | 0 | 0.0792 | 0.0792 (0.0692) | 0.222 | 1 (0.0874) | 1.44 | 0.18 (0.17) | 0 (0.0874) |
| 50 × 30 | kappa – thetat | 10 | 0 | -0.0219 | -0.0219 (0.0566) | 0.171 | 1 (0.0874) | 1.2 | -0.0427 (0.18) | 0 (0.0874) |
| 20 × 100 | kappa – thetat | 10 | 0 | 0.0506 | 0.0506 (0.0473) | 0.151 | 1 (0.0874) | 1.01 | 0.2 (0.186) | 0 (0.0874) |
| 50 × 100 | kappa – thetat | 10 | 0 | -0.112 | -0.112 (0.0771) | 0.257 | 0.9 (0.118) | 0.71 | -0.663 (0.412) | 0.1 (0.118) |
| 20 × 300 | kappa – thetat | 10 | 0 | -0.105 | -0.105 (0.0751) | 0.248 | 0.9 (0.118) | 0.85 | -0.488 (0.341) | 0.1 (0.118) |
| 50 × 300 | kappa – thetat | 10 | 0 | -0.0675 | -0.0675 (0.0276) | 0.107 | 1 (0.0874) | 0.584 | -0.446 (0.182) | 0 (0.0874) |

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
| 20 × 30 | Population means | kappa | 0.0293 (0.312) | 0.988 (0.233) | 0.988 |
| 20 × 30 | Population means | thetat | -0.3 (0.535) | 1.69 (0.399) | 0.987 |
| 20 × 30 | Between-subject SDs | kappa | -0.42 (0.31) | 0.981 (0.231) | 0.985 |
| 20 × 30 | Between-subject SDs | thetat | 0.111 (0.326) | 1.03 (0.243) | 0.952 |
| 50 × 30 | Population means | kappa | 0.141 (0.41) | 1.3 (0.306) | 0.996 |
| 50 × 30 | Population means | thetat | -0.24 (0.157) | 0.495 (0.117) | 0.995 |
| 50 × 30 | Between-subject SDs | kappa | -0.53 (0.27) | 0.854 (0.201) | 0.993 |
| 50 × 30 | Between-subject SDs | thetat | 0.0752 (0.36) | 1.14 (0.269) | 0.982 |
| 20 × 100 | Population means | kappa | 0.261 (0.159) | 0.504 (0.119) | 0.992 |
| 20 × 100 | Population means | thetat | 0.132 (0.227) | 0.718 (0.169) | 0.992 |
| 20 × 100 | Between-subject SDs | kappa | 0.222 (0.249) | 0.786 (0.185) | 0.994 |
| 20 × 100 | Between-subject SDs | thetat | 0.187 (0.233) | 0.735 (0.173) | 0.978 |
| 50 × 100 | Population means | kappa | 0.306 (0.173) | 0.547 (0.129) | 0.997 |
| 50 × 100 | Population means | thetat | -0.68 (0.365) | 1.15 (0.272) | 0.997 |
| 50 × 100 | Between-subject SDs | kappa | -0.319 (0.331) | 1.05 (0.246) | 0.998 |
| 50 × 100 | Between-subject SDs | thetat | -0.222 (0.299) | 0.946 (0.223) | 0.993 |
| 20 × 300 | Population means | kappa | -0.209 (0.309) | 0.976 (0.23) | 0.994 |
| 20 × 300 | Population means | thetat | -0.64 (0.345) | 1.09 (0.257) | 0.993 |
| 20 × 300 | Between-subject SDs | kappa | -0.0542 (0.247) | 0.782 (0.184) | 0.996 |
| 20 × 300 | Between-subject SDs | thetat | 0.0691 (0.342) | 1.08 (0.255) | 0.984 |
| 50 × 300 | Population means | kappa | 0.378 (0.235) | 0.742 (0.175) | 0.998 |
| 50 × 300 | Population means | thetat | -0.216 (0.165) | 0.523 (0.123) | 0.997 |
| 50 × 300 | Between-subject SDs | kappa | 0.195 (0.349) | 1.1 (0.26) | 0.999 |
| 50 × 300 | Between-subject SDs | thetat | 0.0685 (0.152) | 0.481 (0.113) | 0.995 |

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
:   932784a4ba60e23ed5d8c5f205690984

Defaults
:   bmmtools 0.3.1 entry

Reference design
:   100 trials and more (the grid's second number of trials)

Data generator
:   –

Owner
:   Gidon Frischkorn

| Parameter | Population mean | Between-subject SD |
|-----------|-----------------|--------------------|
| kappa     | 3               | 0.3                |
| thetat    | 1.39            | 0.6                |

True values on the link scale {.data}

The plan's recovery grid, each design 10 times under the seed 2026:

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
| Parameter recovery | 6 designs, 10 data sets each | chains 4; iter 3000; warmup 1000; cores 4; backend cmdstanr |
| Simulation-based calibration | 20 subjects, 50 trials, 100 data sets | chains 4; iter 1000; backend cmdstanr; warmup 500; control adapt_delta = 0.95 |
| Prior predictive check | 20 subjects, 50 trials, 500 draws | chains 2; iter 1000; backend cmdstanr |

Sampler settings {.data}

Prior of the
calibration![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

The calibration's prior: bmm's default priors.

A calibration speaks for the region of its prior only; the recovery fits
under bmm's default priors.

Software, machine and
time![](data:image/svg+xml;base64,PHN2ZyB2aWV3Ym94PSIwIDAgMjQgMjQiIHdpZHRoPSIxNiIgaGVpZ2h0PSIxNiIgYXJpYS1oaWRkZW49InRydWUiPjxwYXRoIGQ9Ik05IDZsNiA2LTYgNiIgLz48L3N2Zz4=)

bmm
:   1.4.2.9000

bmmtools
:   0.3.1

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
:   2026-12-01 23:27:09 UTC

Seconds
:   2.31

### Seconds per check

Run record
:   2.31

Prior predictive check
:   22.8, read from an earlier run

Simulation-based calibration
:   6330, read from an earlier run

Parameter recovery
:   1.78

Computation
:   0.0127

Identifiability
:   0.0556

Individual differences
:   0.0046

Data requirements
:   0.0762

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

The stored headline of this result: validated at plan 0.1.0 (hash
932784a4).

The run was made with bmmtools 0.3.1 and is judged here by bmmtools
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
