# The verdict of every stage against the plan's criteria

**\[experimental\]**

## Usage

``` r
verdict_table(result)
```

## Arguments

- result:

  A `bmmtools_validation`.

## Value

A tibble with `stage`, `title`, `required`, `gates` (whether the stage's
verdicts enter the headline; see `gating` in
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)),
`status` (the stage's), `criterion` (the bar in words), `value` (the
number judged), `pass` (`TRUE`, `FALSE`, or `NA` when the stage did not
run or the criterion cannot be evaluated), `note`, `label` (the
criterion in a few words), `needed` (the bar, such as `"at least 80%"`)
and `shown` (the value as a card prints it beside the bar, `NA` when
there is none). A stage that did not run has one row, without a `shown`;
its `label` and `needed` are those of the stage's first criterion for
the SBC, recovery, computation, individual differences and data
requirements stages, and `NA` for the others.

## Details

One row per criterion, with the bar written out, so a card can print the
criterion next to its verdict rather than a bare pass or fail. The last
three columns say the same in the short form a card opens with.

The criteria are the plan's (see
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md),
"Criteria"):

- prior predictive: the largest floor or ceiling rate under the
  calibration's prior (or bmm's defaults when the calibration uses them)
  at most `prior_bound_rate_max`; not judged for a response without a
  known range.

- SBC: no ranked variable outside the `sbc_ecdf_prob` simultaneous ECDF
  band, and at most a share `sbc_flagged_fits_max` (0.05) of the fits
  failing a check (a high Rhat, a low rank ESS or missing diagnostics),
  a fit failing two counted once; the value is that share and the note
  gives the count ("3 of 100 fits flagged; the criterion allows up to
  0.05 (5 of 100)"). With `sbc_flagged_fits_max = 0` the second row asks
  for no failed check in any fit, and its value is the number of failed
  checks, so a fit that fails two counts twice. The checks read the Rhat
  and ESS that `sbc_diagnostics_source` names, and both rows say which:
  SBC's statistics of each fit's draws taken as one chain (`"sbc"`, the
  default) or the statistics over each fit's chains (`"chains"`). Under
  `"chains"`, a calibration stored without the per-chain values is not
  judged until its stage reruns.

- computation: of the recovery fits from the reference design upward
  (every design with at least the plan's `reference_trials`), the share
  whose largest Rhat and number of divergent transitions are within the
  bars of the plan's `convergence` at least `convergence_rate_min`. A
  cell without a fit fails. A fit whose effective sample size is below
  its bar is not failed for it; the note counts such fits.

- recovery, five rows, or three for a plan without a subject-varying
  parameter (no `sds` above 0), which has no SD or subject row to judge:
  the coverage of every population parameter, pooled over the designs,
  not below `coverage_level` by a one-sided binomial test at
  `coverage_alpha` divided by the number of parameters; the same test
  for the between-subject SDs; the mean z-score of every population
  parameter over its fits from the reference design upward within
  `bias_z_max` of 0; for every subject-varying parameter, the mean over
  all fits of the share of a fit's subject intervals that cover the
  truth at least `subject_coverage_min`; and at least `reps_min`
  replications of every design, without which this row is not judged.
  The coverage of each design is reported, not judged.

- identifiability: at the largest design, every population parameter's
  mean contraction above `contraction_min` and its mean z-score within
  `z_mean_max` of 0.

- individual differences: the coverage of every generating correlation
  held to the same pooled test, divided by the number of correlations.

- data requirements: every subject-varying parameter reaches
  `r_low >= read_off_r_low` within the grid at `read_off_n_subjects`
  subjects, the value being the largest read-off over the parameters; a
  parameter the grid gave no person-level correlation is not judged. Its
  coverage leg is the recovery criterion's pooled test, repeated as a
  second row: a per-design coverage bar changed or removed a calibrated
  `ezdm` model's read-off in 24 % to 56 % of runs at 10 replications.

- agreement: reported, not judged.

- posterior checks: reported, not judged, in three rows: the largest
  share of observations whose Pareto k exceeds loo's threshold, the
  number of parameters priorsense flags (counted once per design), and
  the smallest posterior predictive p-value of
  [`bmm::ppp()`](https://venpopov.com/bmm/reference/ppp.html).

By default the prior predictive check, identifiability and the data
requirements are reported without gating the headline; the plan's
`gating` changes which stages gate (see
[`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)).
A result stored under other defaults is judged by the criteria and
defaults of the installed bmmtools for every criterion its plan does not
set.

The ECDF band is simultaneous over the ranks of one variable; it is not
corrected for the number of variables, so with more ranked variables a
calibrated model leaves some band more often.
