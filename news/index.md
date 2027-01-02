# Changelog

## bmmtools (development version)

- The validation card has a new layout. It opens with the verdict, the
  reason for it and three facts. Each check is one line that unfolds to
  its criteria, and the checks that count for the verdict stand first.
  The results by design have a filter, charts, and tables that also show
  without JavaScript. Call
  [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  on a stored result to get it. A `template` of your own finds what the
  card says in words in the element `card` of its `result`.
  [`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md)
  gains `label`, `needed` and `shown`, the short form of each criterion
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  names the version and the settings of the model under its title, so
  that the cards of `sdm()` with its two activations can be told apart.
  After
  [`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
  the card also gives the headline of the run when a later build of the
  same development version of bmmtools judged it otherwise; before, it
  did so only when the version differed. Render a card again to get both
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- The package website has a new page, “Validation cards”, with its own
  entry in the navigation bar. It explains what a card says and lists
  each published card with its model, verdict, bmm and bmmtools versions
  and the date its run finished, and links to the card and to its JSON
  summary. Cards of development builds of bmm are listed apart. The
  first cards are those of `ezdm` and `mixture2p` under the plans
  bmmtools ships, and one of `mixture2p` under bmm’s own plan, run with
  a development build of bmm
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  printed whole numbers and sampler settings rounded to three digits: a
  seed of 2603 read 2600, and `adapt_delta = 0.9995` read 1. Both are
  now printed in full. The card also gives its start time in UTC, says
  when a run was resumed, whether the plan set the calibration’s
  tolerance, what a judgement by another version means, and the design
  of the prior check and the calibration. Render a card again to correct
  it ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- A result judged again with
  [`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
  keeps the headline the run was given, as `run_headline`.
  [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  prints it under the verdict, and
  [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  writes it beside `headline`. A result judged and saved by an earlier
  bmmtools has none: judge the run’s own result again
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- A result of an older bmmtools, judged again with
  [`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md),
  no longer calls a stage “not built” that your bmmtools has: its status
  is `"not run"`, the card and its JSON say that the run had no such
  stage, and the stage does not enter the headline. A new
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  runs it.
  [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  now shows the reference’s `source`, `package`, `version`, `call` and
  `date` as
  [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  writes them: a path under a home or temporary directory becomes its
  file name. Other local paths can remain, so look for them before you
  publish a card
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- The validation card and the file from
  [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  now name the reference implementation the agreement stage compared
  with, and the fit that was compared. The card says so in its agreement
  check. The file has a new key `agreement` (`null` without a reference)
  with the reference’s `source`, `package`, `version`, `call` and `date`
  and `compared`, the design and replication of the fit; missing and
  empty values are left out. The agreement rows of
  [`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md)
  carry that design in `condition`. A result stored earlier names the
  reference only;
  [`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
  adds the fit
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  gains `benchmark`: given a
  [`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
  result or its record, the card shows beside the sampler’s results the
  milliseconds per gradient, the ESS per chain-second, the speed-up over
  one thread (where a one-thread run defines it), the converged and
  failed runs and the machine, with its load at the start and at the
  end. `write_card_summary(benchmark =)` takes the same record and fills
  the `benchmark` key, which stays `null` without one; its `record` path
  is `cards/<card>/benchmark-summary.csv`. Both refuse a record of
  another model or bmm build. The record is not stored in the result
  ([\#57](https://github.com/GidonFrischkorn/bmmtools/issues/57)).

- New
  [`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
  (experimental) measures one model’s cost per gradient and ESS per
  second on a fixed design from a
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md),
  per thread count, and returns a record to publish with
  [`write_benchmark_record()`](https://www.gfrischkorn.org/bmmtools/reference/write_benchmark_record.md)
  into the card’s folder (the model’s name unless you pass `card`). It
  has the load at the start and end; the start alone decides whether it
  is publishable. Run again with that record as `reference`,
  [`benchmark_gate()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_gate.md)
  judges the current code against the published one at a bar of 1.2 and
  states how likely an unchanged model was to pass. The
  [`validation_defaults()`](https://www.gfrischkorn.org/bmmtools/reference/validation_defaults.md)
  entries gain `benchmark$design`
  ([\#57](https://github.com/GidonFrischkorn/bmmtools/issues/57)).

- [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)
  gains `order = "rotate"` and `seeds` (one per round); every row gains
  `load_start` and `load_end`, the machine’s load around the fit.
  [`benchmark_metrics()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_metrics.md)
  now also measures a cmdstanr `CmdStanMCMC` fit
  ([\#57](https://github.com/GidonFrischkorn/bmmtools/issues/57)).

- New
  [`write_explorer_data()`](https://www.gfrischkorn.org/bmmtools/reference/write_explorer_data.md)
  writes a recovery grid’s fits, cells, summary and the design profiles
  of
  [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md),
  with their bars, to a JSON file with a schema version, the run’s
  versions and its run record. The new article “The EZ diffusion
  recovery, one design at a time” uses it for a cell explorer: pick
  subjects, trials, level and parameter to see that design’s estimates
  against the truth and its place on the profiles
  ([\#43](https://github.com/GidonFrischkorn/bmmtools/issues/43)).

- New defaults judge a validation card. The computation verdict judges
  Rhat and divergences from the reference design upward. The SBC verdict
  lets 5% of fits fail a check. The prior check, identifiability and
  data requirements no longer gate the headline. In
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md),
  `criteria = list(sbc_flagged_fits_max = 0)` brings back the SBC row
  that counts checks;
  `gating = c(prior_predictive = TRUE, identifiability = TRUE, data_requirements = TRUE)`
  makes the three stages gate; `reference_trials` at the smallest number
  of trials judges every design. No setting brings the effective sample
  size back into the computation verdict
  ([\#103](https://github.com/GidonFrischkorn/bmmtools/issues/103)).

- For a plan with a subject-varying parameter, the recovery verdict
  gains four rows: the coverage test for the between-subject SDs; each
  population parameter’s mean z-score from the reference design upward
  within `bias_z_max` (0.5); the mean subject-level coverage of at least
  `subject_coverage_min` (0.90); and at least `reps_min` (10)
  replications per design, below which the card is “not judged”. A plan
  without one gains the bias and the replications rows.
  `criteria = list(reps_min = 2, bias_z_max = 1, subject_coverage_min = 0.8)`
  relaxes the last three.
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  gains `reference_trials`, by default the grid’s second number of
  trials, and `reference_trials_reason`
  ([\#103](https://github.com/GidonFrischkorn/bmmtools/issues/103)).

- New
  [`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)
  says what each design of a validation supports: the interval width on
  population means, the width and detection rates of correlations, the
  median subject-level r labelled “good”, “adequate”, “limited” or “not
  recommended”, and the fits with sampling problems.
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  stores it as `guidance`, and the card prints it in its results by
  design. [`summary()`](https://rdrr.io/r/base/summary.html) of a
  recovery gains `r_median`, and
  [`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md)
  gains the rows `r_median`, `power` and `false_positive_rate`
  ([\#103](https://github.com/GidonFrischkorn/bmmtools/issues/103)).

- [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  gains `guidance` and the plan’s `reference_trials`, both `null` for a
  result stored without them. A result stored earlier has no guidance
  until it is run again; when its stored numbers lack the guidance
  items,
  [`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)
  returns the items they hold with a message
  ([\#103](https://github.com/GidonFrischkorn/bmmtools/issues/103)).

- New
  [`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
  judges a stored validation result again with the installed bmmtools,
  without a fit: it recomputes the numbers, guidance, verdicts and
  headline from the stored stages and records the judging version as
  `judged_by`. A result stored by an earlier bmmtools keeps its old
  verdicts and has no guidance until it is re-judged: save the returned
  result, then render its card, which names the judging version beside
  the run’s. The message of
  [`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)
  on such a result now names it.
  [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  gains `judged_by`, the judging version, `null` for a result never
  re-judged
  ([\#103](https://github.com/GidonFrischkorn/bmmtools/issues/103)).

- A validation stage that failed with an error naming a file wrote the
  local path (home or temporary directory, run directory) into the
  stored result and the card.
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  now replaces the path by the file’s name, or by `<path>` for a
  directory, in stage errors, stage warnings and check notes. Results
  stored by an earlier version keep their paths; rerun them with
  `refit = "always"` to replace them
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- New
  [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  writes what a validation card says to a JSON file for programs: the
  headline, every stage’s verdict, criteria and numbers, the data
  requirements and the run record.
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  now records the model’s version, bmm’s model-contract version and the
  prior-set version in its `run_info` rows, and
  [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
  gains `bmm_ref`, the commit of a bmm installed from GitHub. A summary
  of a result stored earlier has `contract_version`, `prior_set_version`
  and `bmm_ref` as `null`, and the model’s version from the stored model
  ([\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- A validation card whose SBC calibration lost one or more fits (a fit
  that stopped on its data) flagged ranked variables as outside the
  simultaneous ECDF band although their ranks were uniform. The band now
  uses the bin count of the planned number of simulations, so a failed
  fit no longer changes it; cards with no failed fit are unchanged. A
  stored result keeps its verdicts, so re-rendering its card does not
  change them:
  [`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md)
  on the stored result gives the corrected SBC verdict, and running
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  again updates the card
  ([\#101](https://github.com/GidonFrischkorn/bmmtools/issues/101)).

- New
  [`check_loo()`](https://www.gfrischkorn.org/bmmtools/reference/check_loo.md),
  [`check_prior_sensitivity()`](https://www.gfrischkorn.org/bmmtools/reference/check_prior_sensitivity.md)
  and
  [`check_pp()`](https://www.gfrischkorn.org/bmmtools/reference/check_pp.md)
  record PSIS-LOO’s Pareto k (loo), power-scaling prior sensitivity
  (priorsense) and bmm’s posterior predictive p-values for one fit as
  tidy tables.
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  runs them as the `posterior_checks` stage on one stored recovery fit
  per design, fitting nothing new, and the card reports them without
  judging them. A plan made with an earlier version keeps the stage “not
  built”; remake it with
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  to run it
  ([\#20](https://github.com/GidonFrischkorn/bmmtools/issues/20)).

- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md)’s
  warning about fits that did not converge now adds one line with the
  per-chain counts (Rhat above the bar, tail ESS below it, among the
  fits with per-chain values) when they differ from SBC’s, which joins
  each fit’s draws into one chain. It also warns when only the per-chain
  values fail. When the counts agree, the warning is unchanged. Verdicts
  are unchanged; `criteria$sbc_diagnostics_source = "chains"` scores on
  the per-chain values
  ([\#96](https://github.com/GidonFrischkorn/bmmtools/issues/96)).

- [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  draws every observable bmm simulates jointly for `ddm`, `cswald` and
  `ezdm` (and `ezcdm`, where bmm provides it). Its default summary adds
  their quantiles and two rates: `rt_sd_small_rate`, the share of cells
  with nearly constant response times, and `angle_uniform_rate`, the
  share whose angles cannot be told from guessing. A `summary` with an
  `observables` argument receives the draws. Prior-predictive numbers
  for these models change under the same seed, and a stored validation
  card reruns that stage
  ([\#62](https://github.com/GidonFrischkorn/bmmtools/issues/62)).

- [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  takes `criteria$sbc_diagnostics_source`. With `"chains"`, the SBC
  verdict reads each fit’s Rhat and tail ESS computed over its chains
  instead of SBC’s statistics, which join a fit’s draws into one chain
  and can pass chains that settle in different places. The default
  `"sbc"` keeps every verdict as it was; the criterion and the card now
  say which source was read.
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md)
  records the per-chain values in
  `attr(results, "bmmtools_sbc")$chains`. Changing the criterion reruns
  nothing; a calibration stored by an earlier version is not judged
  under `"chains"` until its stage reruns
  ([\#63](https://github.com/GidonFrischkorn/bmmtools/issues/63)).

- [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  with `n_draws` above the number of draws in the prior fit stopped with
  a brms error. It now caps `n_draws` at what the fit holds and reports
  the shortfall, as `n_draws` documents
  ([\#88](https://github.com/GidonFrischkorn/bmmtools/issues/88)).

- The `ezdm` validation entry’s prior reason now says its measurement
  was made under bmm 1.4’s default priors, and that from bmm 1.5.0 bmm’s
  default drift prior equals the calibration’s
  ([\#86](https://github.com/GidonFrischkorn/bmmtools/issues/86)).

- A
  [`recovery_component()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_component.md)
  name must be ASCII letters and digits, starting with a letter, so the
  same name is accepted or refused in every locale. The name the error
  suggests is always valid
  ([\#89](https://github.com/GidonFrischkorn/bmmtools/issues/89)).

- New
  [`design_check()`](https://www.gfrischkorn.org/bmmtools/reference/design_check.md)
  asks whether a planned study is good enough
  ([\#5](https://github.com/GidonFrischkorn/bmmtools/issues/5)). Give a
  bmm model, plausible values on the natural scale (per condition where
  an effect is expected), between-subject SDs on the link scale (with
  conditions also `effect_sds`), and the numbers of subjects and trials
  to compare. It runs the matching
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and prints, per design, how often each effect is detected, the
  false-positive rate where there is no effect, and how well subject
  values are recovered, every rate with its Wilson 95 % interval.
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws it. It
  takes the models
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  simulates.

- The new article “Is my design good enough?” goes through one
  [`design_check()`](https://www.gfrischkorn.org/bmmtools/reference/design_check.md)
  for a reader who has never used bmmtools. It plans a response time
  study with the EZ diffusion model at 20, 50 and 100 subjects: one
  design is too small, one stays undecided and one is large enough. It
  says what to put in, how to read each number of the report, how
  [`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
  names the design, how long the run takes and what the check does not
  tell you
  ([\#5](https://github.com/GidonFrischkorn/bmmtools/issues/5)).

- [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md),
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and
  [`recovery_component()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_component.md)
  refuse a `task_col` that
  [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md)
  cannot use, such as a reserved word (`"if"`, `"NA"`) or a name with
  non-ASCII letters, at the first check, and name the value. Before,
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  wrote `grid.rds` and stopped only when it built the first fit’s
  formula. Use a name of ASCII letters and digits, such as `"task"`
  ([\#72](https://github.com/GidonFrischkorn/bmmtools/issues/72)).

- `fit_ml(method = "optim")` on a model fitted to one row per trial,
  such as
  [`bmm::sdt_yn()`](https://venpopov.com/bmm/reference/sdt_yn.html)
  without `n_trials`, now says that `"optim"` takes the count layout
  (one row per design cell with counts) and points to `method = "stan"`
  or `nll`. It used to say it had no density for the model while listing
  the model among those it has one for
  ([\#82](https://github.com/GidonFrischkorn/bmmtools/issues/82)).

- Data generated through bmm’s `simulate_data()` are now checked for the
  columns of your `trial_design`: if bmm’s result lacks one, generation
  stops and names the missing column. Before, the data came back without
  the column while `trial_design_columns` and the printed summary still
  listed it as a design column
  ([\#82](https://github.com/GidonFrischkorn/bmmtools/issues/82)).

- With a bmm that exports `simulate_data()`,
  [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md),
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md),
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) and
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  simulate `mpt`, `sdt_cdp`, `sdt_rating`, `psychometric_function`, the
  `slot` versions of `mixture2p` and `mixture3p`, models with
  `variable_precision`, and trial-row layouts of the SDT models through
  it, with no `generator` argument
  ([\#22](https://github.com/GidonFrischkorn/bmmtools/issues/22)).
  Results record the source: `sim$generator`, the `generator_source`
  attribute of
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) and
  `generator` in a validation. Other models keep their adapters.

- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  take `workers`, to fit on several R workers in one session
  ([\#19](https://github.com/GidonFrischkorn/bmmtools/issues/19)).
  `workers = 4` starts local workers for the call and stops them at its
  end;
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  starts at most four, never more than it has cells to fit.
  `workers = "plan"` uses the
  [`future::plan()`](https://future.futureverse.org/reference/plan.html)
  you have set. The results and files are those of the same run without
  workers, so a run can be resumed with other workers or none, and your
  session’s bmm and brms options apply on the workers. It needs a single
  number as `seed` and the future package.

- With `workers`,
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  fails a cell whose worker runs another bmmtools, bmm, brms or Stan
  toolchain than your session, with a message that names the difference,
  and warns before it starts when its workers would ask for more cores
  than the machine has
  ([\#19](https://github.com/GidonFrischkorn/bmmtools/issues/19)).

- Every
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  call stops the processes it started (its workers and the chains of
  every fit) when it ends with an error or an interrupt. A run killed
  with `SIGTERM` or `SIGKILL` can leave them running: the new
  [`grid_processes()`](https://www.gfrischkorn.org/bmmtools/reference/grid_processes.md)
  lists them for the runs recorded in a directory, and `kill = TRUE`
  stops them. It needs the ps package
  ([\#19](https://github.com/GidonFrischkorn/bmmtools/issues/19)).

- [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  no longer reruns its stages when only `cores`, `refresh` or `silent`
  change in its `...`
  ([\#19](https://github.com/GidonFrischkorn/bmmtools/issues/19)). A
  validation stored by a call that named one of them reruns once: the
  prior check and the recovery cells are read from their caches, the
  calibration is refitted.

- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) fits
  its data sets under your session’s bmm and brms options, such as
  `brms.backend`, also on the workers of a
  [`future::plan()`](https://future.futureverse.org/reference/plan.html),
  and a fit on a worker with another bmm, brms or Stan toolchain fails
  with a message that names it
  ([\#19](https://github.com/GidonFrischkorn/bmmtools/issues/19)).

- With bmm 1.5.0, a model is read as bmm describes it and no longer from
  the fields of its object
  ([\#47](https://github.com/GidonFrischkorn/bmmtools/issues/47)). A
  model object put together by hand stops with “`model` can’t be read
  through bmm’s `model_spec()`”: build it with its bmm constructor. For
  `ddm()`, `cswald()` and `ezdm()`, `mu` is no longer a fixed parameter:
  [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  refuses `pars` that name it and accepts a covariate called `mu`. With
  bmm 1.4 nothing changes. bmmtools now needs bmm 1.4.2 or later.

- `inverse_link(x, "softplus")` no longer overflows at large values:
  `inverse_link(710, "softplus")` is `710`, where it was `Inf`, and for
  this link a `NaN` comes back as `NA`
  ([\#47](https://github.com/GidonFrischkorn/bmmtools/issues/47)). No
  bmm model has a `softplus` link, so no result for a bmm model changes.

- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  with a single model no longer returns an earlier run’s cells when it
  is called again in the same `dir` with other values or another design
  ([\#69](https://github.com/GidonFrischkorn/bmmtools/issues/69)).
  Before, after a run with `kappa = 8` the same call with `kappa = 5`
  fitted nothing and returned rows whose true `kappa` was 8, and with
  `n_subjects` changed from 5 to 7 the rows were labelled 7 subjects but
  held 5. Such a call now stops before it writes anything and names each
  changed cell. A grid of components is not checked yet.

- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  gains `refit = c("stop", "on_change")`: `"on_change"` simulates and
  fits the changed cells again and reads the rest. A `refit` given to
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  used to reach the fitter’s cache; it is now this argument. Without a
  seed, a `pars`, `sds` or `cors` given as a function is not compared,
  and neither is a user `generator`: use a new `dir` when you change
  one.

- [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  reruns the recovery cells of a changed plan. Before, with other `pars`
  its recovery stage reported “ok”, fitted no cell and kept the old true
  values.

- [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  names the file when a directory’s `grid.rds` is damaged, for example
  cut off by an interrupted copy, and says what to do: run the
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  call that wrote it again. That writes the record anew and refits no
  cell whose results are stored. Before, the call stopped with R’s
  “error reading from connection”
  ([\#72](https://github.com/GidonFrischkorn/bmmtools/issues/72)).

- The `mixture2p` entry of
  [`validation_defaults()`](https://www.gfrischkorn.org/bmmtools/reference/validation_defaults.md)
  writes its SBC prior in the form of the installed bmm: with bmm 1.5.0
  the parameters are `dpar` and the intercept row is
  `class = "Intercept"`, so a fit no longer warns that `nlpar` is
  deprecated. The prior’s values are unchanged, and with bmm 1.4 the
  table is the same as before. With bmm 1.5.0 the plan’s hash differs,
  because its prior has other columns.

- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) takes
  `accept`, a rule that reads each simulated data set and keeps or
  refuses it, so a calibration can be confined to the data a model is
  meant for. A refused data set is dropped with its prior draw and the
  next draw is taken until `n_sims` are kept; the result records the
  rule and how many data sets it refused. In a validation plan the rule
  is `sbc$accept`, with `sbc$accept_reason`, and the card prints both
  with the counts. A rule that refuses nothing gives the same
  calibration as no rule.

- A validation plan can allow a share of the SBC fits to fail a
  convergence check: `criteria$sbc_flagged_fits_max` counts fits, not
  checks (Rhat above 1.05, rank ESS ratio below 0.5, or a missing
  diagnostic), and the stage passes when at most that share of fits is
  flagged; 0.05 allows 5 of 100
  ([\#63](https://github.com/GidonFrischkorn/bmmtools/issues/63)). The
  default 0 judges as before.

- `validation_plan(gating =)` says by stage whether its verdicts gate
  the headline; `c(prior_predictive = FALSE, data_requirements = FALSE)`
  reports both without letting them withhold “validated”
  ([\#63](https://github.com/GidonFrischkorn/bmmtools/issues/63)). By
  default the required stages gate, as before.
  [`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md)
  gains a `gates` column, and the card names the stages it reports
  without gating and states a non-zero SBC tolerance. Neither field
  enters a stage’s key: changing them reruns nothing and changes the
  plan’s hash. A plan that sets neither keeps its hash.

- [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)’s
  default summary judges a model fitted to one row per trial per
  simulated subject
  ([\#62](https://github.com/GidonFrischkorn/bmmtools/issues/62)): from
  bmm 1.5.0, `sdt_yn`, `sdt_mafc`, `sdt_rating`, `sdt_ranking`,
  `sdt_cdp` and `mpt` without count columns. Per-cell rates described
  the row format there. The default now counts (draw, subject) pairs
  under `response = "per subject"`: `floor_rate`, `ceiling_rate` (not
  for `mpt`), `bound_rate_any` and three quantiles of a per-subject
  accuracy index. The subject is the formula’s single grouping factor.
  The `rate_unit` and `range_reason` attributes name the unit and the
  definitions. A given `range` or `summary` works as before, and
  aggregated models give the same rows as before.

### Developer-facing changes

- A bmm model is read through `R/model-metadata.R`; a test fails on a
  new direct read of a model’s field
  ([\#47](https://github.com/GidonFrischkorn/bmmtools/issues/47)).
- A weekly `cards` workflow reports which published validation cards are
  current, stale or missing and opens an issue for a red one; it fits
  nothing
  ([\#56](https://github.com/GidonFrischkorn/bmmtools/issues/56)).

## bmmtools 0.3.1

- A new test lists the bmm models and versions bmmtools cannot simulate
  and fails on any that neither a checked adapter nor a listed exception
  covers
  ([\#48](https://github.com/GidonFrischkorn/bmmtools/issues/48)). On
  CRAN bmm 1.4.1 and 1.4.2 the exceptions are `mpt`, `sdt_cdp` and the
  three `sdt_rating` versions. A `simulate_data()` method in bmm does
  not count until
  [\#22](https://github.com/GidonFrischkorn/bmmtools/issues/22).

- `sdm()`’s `activation` and `scaling` (bmm 1.5.0) reach `rsdm()` and
  `dsdm()` in the built-in generator and density, so a Laplace model is
  simulated and scored as one; before, both used the von Mises
  activation
  ([\#52](https://github.com/GidonFrischkorn/bmmtools/issues/52)).

- The flat priors of
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  name the parameters of bmm 1.5.0’s circular mixtures with `dpar =`,
  which they now are, so bmm no longer translates them and warns on
  every fit
  ([\#52](https://github.com/GidonFrischkorn/bmmtools/issues/52)).

- The circular adapters work with bmm’s rebuilt `mixture2p`, `mixture3p`
  and `imm`
  ([\#52](https://github.com/GidonFrischkorn/bmmtools/issues/52)). bmm
  1.5.0 renames their location `mu1` to `mu`; the adapters and the
  `mixture2p` density read the name from the model, so they work with
  CRAN 1.4.1 and with bmm’s development version. `mixture2p` and
  `mixture3p` now come in the versions `simple`, `slot` and
  `slot_averaging`, and all three models take
  `variable_precision = TRUE`. The adapters simulate the fixed-precision
  `simple` model (and `imm`’s `full`, `bsc` and `abc`) only. Any other
  version is now refused with an error that names the model and the
  version. Before, the slot versions and a variable-precision
  `mixture2p` failed with an unrelated internal error, and `mixture3p`
  and `imm` with `variable_precision = TRUE` were simulated at a fixed
  precision without a word. Supply `generator =` for those versions.
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  refuses such a model before it writes `grid.rds`,
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) with
  its default generator before the prior fit rather than after it, and
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  without a `generator` rather than letting
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  fail stage by stage. Such a model is planned under its version’s name
  (`mixture2p_slot`), never the simple model’s entry. A model is read as
  the version its class names; one without a version class (a hand-made
  model) is read as the version its `$version` states, so a stated
  `"simple"` is simulated and a stated `"slot"` is refused. `imm`’s
  adapter passes the model’s `b` to `rimm()`, 1 where the model has
  none. A stored simulation whose truth names `mu1` is scored as it was:
  against a fit that names the location `mu`, the `mu1` row is reported
  as unmatched, not renamed.
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  gives every circular model the response range from −π to π, whatever
  its version.

- [`prior_sd_table()`](https://www.gfrischkorn.org/bmmtools/reference/prior_sd_table.md),
  and with it `prior_sd = "analytic"`, reads the priors of a
  distributional parameter’s population intercept, which sits on the
  class `Intercept`
  ([\#52](https://github.com/GidonFrischkorn/bmmtools/issues/52)). This
  covers bmm 1.5.0’s `kappa` and `thetat` and, on CRAN 1.4.1 as well,
  the distributional parameters of `sdm` and `ezdm`, whose intercepts
  had no row before and now get one. brms centres that intercept when
  the parameter has other population coefficients, so the reported
  intercept’s prior SD is `sqrt(sd_I^2 + sum(m_j^2 * sd_j^2))` over the
  predictor means `m_j`. `prior_sd = "analytic"` and
  [`prior_sd_table()`](https://www.gfrischkorn.org/bmmtools/reference/prior_sd_table.md)
  of a fit read the means from the data and give that SD. The intercept
  is `NA`, with a message that says why, when the means are unknown (a
  bare prior table), when a slope it needs is flat or bounded (the
  message names the slope), or when a grid row’s means differ between
  its replications (covariates drawn per replication; the message names
  the row). A fit whose data cannot be read gives a warning with the
  error. Bounds set on a class prior now bound each of its coefficients,
  as in brms, so such a coefficient’s SD is `NA` rather than the
  unbounded value. Before, the intercept had no row of its own: with a
  single slope, that slope was reported under the parameter’s name at
  level `population`, so
  [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  scored the intercept’s contraction against the slope’s prior SD
  without a message; with several slopes, the slopes were reported at
  level `population` and scored as population values. A distributional
  parameter’s slopes are now reported as `<parameter>_<predictor>` at
  level `effect`.
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)’s
  warning about flat slopes names the parameter of a distributional
  parameter’s slope too.

- The article script `hierarchical-vs-ml.R` calls
  [`bmm::parameter_info()`](https://venpopov.com/bmm/reference/parameter_info.html)
  in place of
  [`bmm::parameters()`](https://venpopov.com/bmm/reference/parameters.html),
  which bmm 1.6.0 removes
  ([\#54](https://github.com/GidonFrischkorn/bmmtools/issues/54)).

- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  can split one grid over several R processes
  ([\#19](https://github.com/GidonFrischkorn/bmmtools/issues/19)). The
  setup call, `cells = integer(0)`, writes `grid.rds`, runs the
  preflight and the prior fits of `prior_sd`, and simulates every cell,
  but fits none. Each process then runs the same call with `cells` set
  to one element of the new `grid_tasks(grid, reps, n)`, which cuts the
  cells into `n` runs of consecutive cells. A cell keeps the seed and
  the file names the full grid gives it, so the slices together write
  the cells one sequential run writes, and
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  reads them as one grid. A slice checks its call against `grid.rds`,
  including the prior, model, formula, fitter arguments and `prior_sd`
  the setup call recorded, and stops if they differ or if there is no
  setup. A slice may name fewer `cores`; its sidecars then record those
  `cores` among the sampler arguments, which no result reads. It never
  writes `grid.rds` or `prior-sd.rds`, and it never runs a preflight. A
  full run (`cells = NULL`) in a `dir` that a setup call wrote, with the
  setup call’s arguments, leaves `grid.rds` as it is. One with another
  prior, model, formula, fitter arguments (other than `cores`) or
  `prior_sd` rewrites `grid.rds` without the key the slices are checked
  against, so later slices stop until the setup call is run again. One
  with another `seed` or `reps` keeps the key: it rewrites `grid.rds`
  with its own values, and slices started after it has returned are
  checked against those; one with other `cores` keeps it too. `cells`
  needs a single number as `seed`; the component form and `smoke = TRUE`
  do not take it.

- A launcher for split grids ships in `inst/templates/vm/`. You copy the
  files and edit `grid-args.R`, which holds the grid’s call once.
  `launch.sh` runs the setup call, then starts K slices in the
  background under `nohup`, each logging to a file that ends with
  `EXIT <status>`. It sets K to the machine’s cores divided by chains ×
  threads and refuses a larger K without `--force`. `--status` shows
  each slice as finished, running or stopped, `--rerun k` restarts one,
  and a launch is refused while a slice of the last one still runs. One
  launch runs at a time: a lock in `<dir>/logs/` refuses a second launch
  while one sets up or starts the same grid, or while the setup call of
  a launch killed with `kill -9` still runs, and a lock whose launch and
  setup are both gone is taken over. Stopping the launcher stops its
  setup call. A slice counts as running while its R process does, also
  after a `kill -9` on its recorded pid. Where `ps` works, a pid that
  another process has taken since (as after a restart, or by another
  grid’s slice) does not count, and a `kill` of a slice’s pid stops its
  R and the processes R started, Stan chains included; without a working
  `ps` the launcher says so. `--status` also reports the setup call, a
  `~` in `dir` is expanded as R expands it, and unknown options are
  refused. The new article “Running a grid on a cloud VM” walks through
  it, including a SLURM array sketch.

- Every
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  call that reaches its cells now leaves a record in `<dir>/run-info/`
  (the component form does not), so a grid run by several processes says
  which process ran which cells.
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  return these records as `attr(x, "run_info")`, one row per call. A row
  holds the cells the call ran, how many sidecars it reused and how many
  fits failed, its start and end, the scheduler job and array task when
  SLURM, PBS, LSF or SGE set them, and every
  [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
  column. The end and the two counts are `NA` while the call runs, and
  stay `NA` for a call that never finished its cells: a process that was
  stopped, or an R error outside a cell’s fit once the cells had
  started.
  [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
  itself is unchanged.

- [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  plots recovery across the designs of a grid: a metric against trials
  per subject on a log axis, one line per number of subjects and a panel
  per term (`type = "profile"`), for population means, SDs, subject
  parameters or model correlations; the share of fits passing the
  convergence gate and the checks the others failed, per design
  (`"convergence"`); and coverage pooled over every design per term and
  level (`"coverage"`). Seconds per fit and the pass rate are profiles
  too. Each error bar has one documented source: ±1 Monte Carlo standard
  error for bias, RMSE, interval width and contraction, a 95 % Wilson
  interval for rates, and `r_low` to `r_high` for `r`
  ([\#43](https://github.com/GidonFrischkorn/bmmtools/issues/43)).

- The article “Recovering the EZ diffusion model on the standard grid”
  now opens each section with a figure from
  [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  or
  [`plot_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/plot_recovery.md):
  the convergence gate and the seconds per fit by design, the
  population, SD, subject and correlation profiles, coverage pooled over
  the designs, and one replication of the smallest and largest design.
  Its tables are folded under the figures. It now says which parameter
  has the lowest bulk effective sample size across the fits (in most
  fits, passing the gate or not, a between-subject correlation), read
  from the stored fits by a new precompute step. It also gives the
  pooled coverage of the population `ndt` 50 % intervals, which in this
  run are wider than their nominal mass. It checks its read-off of
  trials against `smallest_design(coverage_check = TRUE)`
  ([\#43](https://github.com/GidonFrischkorn/bmmtools/issues/43)).

- A fit is now reproducible from its `seed`, which fixes the 0.3.0 known
  limitation. bmm draws the initial values of every chain from R’s
  random number generator inside the fit, and
  [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  passed the seed to the sampler only, so two runs of a grid with the
  same `seed` simulated the same data but drew different chains.
  [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  now calls the fitter under `withr::with_seed(seed)`, which restores
  the caller’s random number stream afterwards; so do
  [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)
  around each fit and
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md)
  around
  [`SBC::compute_SBC()`](https://hyunjimoon.github.io/SBC/reference/compute_SBC.html).
  On an `ezdm` cell fitted with the cmdstanr backend the same `seed` now
  gives identical initial values and identical draws, with 1 or 4 cores,
  and so does a `mixture2p` fit with 2 cores under rstan 2.32.7 and
  cmdstanr 0.9.0, run in two fresh R sessions. All three functions
  refuse to fit under a `seed` larger than `.Machine$integer.max` in
  absolute value, which R’s generator does not take;
  [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  still reads back a fit already cached under one. Not covered:
  [`brms::threading()`](https://paulbuerkner.com/brms/reference/threading.html)
  with its default `static = FALSE` once the data are split
  (`static = TRUE` repeats), the caller’s
  [`RNGkind()`](https://rdrr.io/r/base/Random.html) (a future with
  `future.seed = TRUE` uses L’Ecuyer-CMRG), and another platform’s
  random number arithmetic. In
  [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)
  with one data frame and a `seed`, every run is the same fit, so the
  interval on the ratios reflects only timing noise. The cache key is
  unchanged, so a fit cached by 0.3.0 or earlier is still read back as
  it was; the cache’s meta file and the fit’s `bmmtools_cache` attribute
  now record `rng_seeded`, which is `NA` for those fits.

- The `ezdm` entry of
  [`validation_defaults()`](https://www.gfrischkorn.org/bmmtools/reference/validation_defaults.md)
  now runs its calibration (SBC) under a narrower prior than bmm’s:
  `normal(0, 2)` on the drift intercept and half-normal SDs (0.5 on
  drift, 0.3 on bound and non-decision time), scaled so that the entry’s
  SDs sit near the prior medians; the bound and non-decision time
  intercepts keep bmm’s priors. Under bmm’s `cauchy(0, 1)` drift
  intercept and exponential SD priors, 2 of 8 calibration fits failed
  the card’s convergence criterion (Rhat 2.13 and 1.06), 4 had
  divergences (up to 109) and 5 hit the maximum tree depth (up to 499 of
  500), at parameter draws such as a drift of -31 and an SD of 2.03 on
  log bound. The entry records why it replaced bmm’s priors, and the
  card prints it. Under the narrower prior the 100-simulation
  calibration passes its ECDF check but still fails the convergence
  criterion, on 5 of 100 fits: 4 at Rhat above 1.05 (up to 1.63) and 2
  at a rank ESS ratio below 0.5 (one fit both), the two worst at small
  boundaries, whose intercept prior is still bmm’s. How to answer that
  is open. The entry’s prior predictive verdict is now judged under this
  prior instead of bmm’s defaults. The entry’s version is now 0.2.0.

- The `mixture2p` entry’s reason for its narrower calibration prior now
  names the bmm build it was measured on: the half
  `student_t(3, 0, 2.5)` SD prior on log kappa that made `rmixture2p()`
  overflow is a development build’s (1.4.1.9000, built 2026-09-04),
  while the defaults of bmm 1.4.1 from CRAN (a `normal(2, 1)` kappa
  intercept and `exponential(1)` SDs) rarely reach such values. The
  prior itself is unchanged and kept, so that the calibration does not
  move with bmm’s defaults. A reason is not part of the plan hash, so a
  stored calibration is read back as it was.

- The card states the prior the calibration ran under, its rows or
  “bmm’s default priors”, with its reason or the words that none was
  given, and that a calibration speaks for the region of its prior only
  while the recovery stage fits under bmm’s default priors. For a stale
  calibration it shows the current plan’s prior and says the stored
  result may have run under another; for an excluded, not applicable or
  not built calibration it describes no prior there. The prior
  predictive section says which prior set its verdict is judged under,
  or that it was not judged, and lists the calibration’s prior itself
  when its draws used it and no calibration section lists it. The SBC
  convergence criterion now says that its value counts failed checks,
  not fits: a fit failing on Rhat and on rank ESS counts twice.

- In
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md),
  a `sbc$prior` other than the entry’s given without a `prior_reason` no
  longer inherits the entry’s reason, so the card does not explain a
  prior that did not run; the entry’s own prior given again keeps it. A
  `prior_check$range` and its `range_reason` follow the same rule. A
  `prior_reason` without a `prior`, or a `range_reason` without a
  `range`, is an error, and so is a reason that is not `NULL` or one
  string with more than white space in it.

- [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  refuses a `prior` in its `...`, and
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  refuses one in `sampler`, `sbc$sampler` and `prior_check$sampler`, for
  every plan, including one that runs the recovery stage only; an
  abbreviation such as `pri`, which
  [`bmm::bmm()`](https://venpopov.com/bmm/reference/bmm.html) would
  match to `prior`, is refused too.
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  also checks the sampler lists of the plan it is given, so a plan read
  back from an older
  [`write_plan()`](https://www.gfrischkorn.org/bmmtools/reference/write_plan.md)
  or edited by hand is refused in the same way. Given there, a prior
  reached every recovery fit, which the card says fits under bmm’s
  default priors, or collided with the prior the prior check and the
  calibration pass themselves, so that they failed.

- The reasons (`sbc$prior_reason`, `prior_check$range_reason`) are no
  longer part of a plan’s hash or of a stage’s key, so rewording one
  reruns nothing. Plan hashes, and the keys of the prior predictive and
  calibration stages, change once because of this: a run directory made
  before it reruns those two stages once under `refit = "on_change"`,
  and reads them as stale under `refit = "never"`.

- [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  renders the validation card of a
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  result to one self-contained HTML file: the headline, the run record
  and the plan, each stage’s verdict beside its criterion, a section per
  stage, and the numbers that moved since an earlier run. Every number
  on the card is read off the stored result; the template types none. It
  needs the quarto package and the Quarto CLI. The recovery and
  individual-differences criteria pool each parameter’s intervals over
  the designs and fail it by a one-sided binomial test at
  `coverage_alpha` (0.05) over the number of parameters; held design by
  design, a calibrated model failed them most of the time at 10
  replications. The `ezdm` entry checks prior predictive mean response
  times against a plausibility range of 0.15 to 5 s
  ([\#21](https://github.com/GidonFrischkorn/bmmtools/issues/21)).

- [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  runs the data requirements stage: the smallest number of trials at
  which every subject-varying parameter’s person-level correlation with
  its generating value has a lower bound (`r_low`) of at least 0.80 at
  50 subjects, read off the recovery grid by
  [`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md),
  with the read-off at 0.70 and 0.90 beside it. Both the bar and the
  number of subjects are criteria of the plan. Its coverage condition is
  the recovery stage’s pooled test: held design by design, it changed or
  removed the read-off of a calibrated `ezdm` model in 24 % to 56 % of
  runs at 10 replications. The stage is not applicable to a model
  without a subject-varying parameter or a grid without two numbers of
  trials at that many subjects
  ([\#21](https://github.com/GidonFrischkorn/bmmtools/issues/21),
  [\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)).

## bmmtools 0.3.0

### Breaking changes

- **A recovery saved by 0.2.0 no longer satisfies the recovery
  contract.** A `bmmtools_recovery` lacks `ci_low_50`, `ci_high_50` and
  `covered_50`
  ([\#1](https://github.com/GidonFrischkorn/bmmtools/issues/1)) and
  `post_mean_link`, `post_sd_link`, `z` and `contraction`
  ([\#16](https://github.com/GidonFrischkorn/bmmtools/issues/16)); a
  `bmmtools_cor_recovery` lacks the same columns but `contraction`.
  Printing or summarising one is an error that names the missing
  columns. The link-scale moments need the draws, so there is no
  in-place fix: run
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  again on the grid’s directory, which re-extracts every cell from its
  cached fit without refitting, or call
  [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md),
  [`recover_subjects()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  or
  [`recover_correlations()`](https://www.gfrischkorn.org/bmmtools/reference/recover_correlations.md)
  on the fits again.
- **A summary saved by 0.2.0 still prints but lacks the columns 0.3.0
  adds**: `coverage_50`, `ci_width_50` and `calibration_intercept`
  ([\#1](https://github.com/GidonFrischkorn/bmmtools/issues/1)), the
  z-score and contraction columns
  ([\#16](https://github.com/GidonFrischkorn/bmmtools/issues/16)), the
  reliabilities, the Monte Carlo standard errors of the rates,
  `ci_level` and a grid’s design columns
  ([\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)).
  Summarise the recovery again to get them.
- **`criterion` of `sdt_yn` means something else under bmm 1.4.1.** A
  simulation or grid stored under 0.2.0 with a development build of bmm
  holds `criterion` truths measured from the midpoint between the noise
  and signal means; bmm 1.4.1 estimates `criterion` from the noise mean,
  so scoring such truths against a new fit reads as bias. Simulate again
  with `bias` in `pars` to keep the old quantity
  ([\#30](https://github.com/GidonFrischkorn/bmmtools/issues/30)).
- SBC results for `sdt_yn`, `sdt_mafc` and `m3` with numbers of options
  from 0.2.0 were computed on fewer trials than `data` described
  ([\#26](https://github.com/GidonFrischkorn/bmmtools/issues/26)), and a
  fit cached without a `backend` is refitted once
  ([\#24](https://github.com/GidonFrischkorn/bmmtools/issues/24)); both
  are described under their changes below.
- [`summary()`](https://rdrr.io/r/base/summary.html) of a recovery
  refuses an argument it does not know instead of ignoring it
  ([\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)).

### Planning a study

- [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md),
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md),
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md),
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  and `fit_ml(method = "optim")` now work without a `generator` for two
  more bmm models
  ([\#8](https://github.com/GidonFrischkorn/bmmtools/issues/8)). The
  four-parameter `ezdm` simulates its response-time summaries per
  boundary from `zr`; a boundary reached fewer than twice leaves them
  `NA`, and bmm (from 1.4.1) keeps such rows. `sdt_ranking` takes its
  set size `m` from the model, or per row from a column of
  `trial_design` when `m` names one, and each row’s number of trials
  from `n_trials` there. Its `sdratio` is the log of the SD ratio, so
  the adapter hands bmm’s generator the ratio itself. `sdt_rating` and
  `sdt_cdp` still need a `generator` of your own: bmm does not yet
  export the map from their parameters to thresholds. A model version
  bmmtools does not know now gets no adapter rather than another
  version’s, so a later version of `ezdm` asks for a `generator`.

- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) now
  reads an `NA` count in `m3` data with numbers of options as 0, as bmm
  does, and takes the row’s number of trials as its total over the other
  counts. It used to stop with an error that the row’s total was not a
  whole number of trials.

- A new article, “Recovering the EZ diffusion model on the standard
  grid”, reports a recovery study of the three-parameter `ezdm` under
  bmm 1.4.1: 20 or 50 subjects, 30, 100 or 300 trials, 10 replications
  each. It covers population values, between-subject SDs, subject
  parameters and the drift-boundary correlation. It also says how many
  trials a person-level correlation of 0.70, 0.80 or 0.90 needs. The
  Monte Carlo standard errors, reliabilities and that read-off are
  computed by hand in the article until
  [`summary()`](https://rdrr.io/r/base/summary.html) reports them
  ([\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)), and a
  validation card will replace the article
  ([\#21](https://github.com/GidonFrischkorn/bmmtools/issues/21)).

- A validation of a bmm model is now one plan and one run.
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  resolves everything a validation needs before anything is fitted: the
  generating values, a grid of designs with its replications, the
  sampler budget, the design point and prior of the simulation-based
  calibration, the prior-check layout, an optional reference
  implementation, the criteria, the seed, the owner and a version, with
  a content hash that changes only when what is planned changes.
  [`validation_defaults()`](https://www.gfrischkorn.org/bmmtools/reference/validation_defaults.md)
  holds the values a plan fills from; entries ship for `mixture2p` and
  `ezdm`, and a model without one needs `pars`.
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  runs the stages in order (run record, prior predictive check, SBC,
  recovery grid, computation, identifiability, individual differences,
  agreement) into one directory, each cached under its own folder. A
  rerun reads every stage whose inputs did not change, a stage that
  fails is recorded with its message while the others run, and stages
  that do not exist yet (data requirements, model recovery, posterior
  checks) are listed as not run with their issue. The result keeps every
  stage’s own object and adds
  [`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md),
  every number a card prints with its Monte Carlo standard error,
  [`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md),
  each criterion in words with its value and verdict, and a headline
  that says “validated” only with the plan version beside it.
  [`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md)
  flags the numbers that moved between two runs by more than their Monte
  Carlo error
  ([\#21](https://github.com/GidonFrischkorn/bmmtools/issues/21),
  [\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).

- bmmtools works with bmm 1.4.1, which offers `criterion` and `bias` of
  `sdt_yn()` and `sdt_rating()` as alternative parameterizations, of
  which a fit estimates one. It read both as free parameters, so
  [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  demanded a value for `bias` and
  [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md)
  wrote a formula bmm rejects. Now one member of each alternative group
  is free: the one `pars` names, or bmm’s default, `criterion`. Naming
  both is an error, and the other member appears in no truth table,
  formula or score.
  [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md)
  gains `pars`, whose names choose the member
  (`recovery_formula(sim$model, pars = sim$pars)`);
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md),
  the components and
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  in a grid follow each cell’s `pars`,
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) and
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  follow their formula (or
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)’s
  `start`), and a formula that estimates the other member is refused
  before anything is fitted. The `sdt_yn` adapter and density pass
  `bias` to bmm when it is the chosen member
  ([\#30](https://github.com/GidonFrischkorn/bmmtools/issues/30)).

- bmmtools now declares `bmm (>= 1.4.1)` in Suggests, the first CRAN
  release with the signal-detection models. Note what bmm 1.4.1 changed
  for `sdt_yn`: `criterion` is measured from the noise mean, and the
  criterion measured from the midpoint between the noise and signal
  means, which development builds of bmm called `criterion`, is now
  `bias`. A script written against such a build that simulates
  `c(d = , criterion = )` keeps running and simulates a different
  quantity; write `bias` to keep the old meaning
  ([\#30](https://github.com/GidonFrischkorn/bmmtools/issues/30)).

- A benchmark module compares implementations of a model on the same
  data:
  [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)
  runs them interleaved (A, B, A, B) and returns one row per run,
  [`benchmark_metrics()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_metrics.md)
  measures a single fit, and
  [`benchmark_compile()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_compile.md)
  times a forced compile on its own. Compile time and sampling time are
  kept apart, and every rate divides by seconds summed over chains
  rather than by wall time, which would make the same fit look cheaper
  on more cores: a run reports `us_per_gradient` (the median over chains
  of chain sampling time over that chain’s leapfrog steps) and ESS per
  chain-second for bulk and tail, over the post-warmup phase and over
  warmup plus sampling.
  [`summary()`](https://rdrr.io/r/base/summary.html) reports the spread
  beside the centre per implementation, and the ratio between
  implementations as a geometric mean of per-pair ratios with a t
  interval on the logs – never a bare quotient. No benchmark fit is
  cached, so none can be served to a recovery grid
  ([\#4](https://github.com/GidonFrischkorn/bmmtools/issues/4)).

- Estimates, recovery rows and correlation estimates gain
  `post_mean_link` and `post_sd_link`, the posterior mean and SD of the
  draws on the link scale. They stay on the link scale whatever `scale`
  a recovery is scored on, because neither is invariant under a
  nonlinear link; `estimate` stays the posterior median. Maximum-
  likelihood rows carry the point estimate and its standard error, and
  `point` correlations `NA`. They are the groundwork for posterior
  z-scores and contraction in
  [`summary()`](https://rdrr.io/r/base/summary.html). A grid cell file
  without them is re-extracted from its cached fit on the next
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  run, without refitting;
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  reads it with `NA` and says so
  ([\#16](https://github.com/GidonFrischkorn/bmmtools/issues/16)).

- Recovery rows gain `z`, the posterior z-score
  `(post_mean_link - truth) / post_sd_link`, and `contraction`,
  `1 - post_sd_link^2 / prior_sd_link^2`, both on the link scale;
  [`summary()`](https://rdrr.io/r/base/summary.html) reports `z_mean`,
  `z_sd` and the mean `contraction`, with `z_mean_mcse` and `z_sd_mcse`,
  and its print shows the first three after `coverage_50`. Together they
  tell a posterior that covers the truth because the data located it
  from one that covers it because it never left a prior that already
  held it. The prior SD comes from the new `prior_sd` argument of
  [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  and
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md):
  a table, a fit with `sample_prior = "only"`, or a one-set
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md);
  `recovery_grid(prior_sd = "fit")` fits the prior once per distinct
  prior set and caches it, and `"analytic"` uses the new
  [`prior_sd_table()`](https://www.gfrischkorn.org/bmmtools/reference/prior_sd_table.md),
  which gives the prior SD in closed form for normal, logistic and
  Student t priors, their halves on standard deviations, and the
  exponential prior bmm puts on them.
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  reuses the table the grid scored with and takes `prior_sd` to replace
  it. Without a source, `contraction` is `NA`; subject rows and
  maximum-likelihood rows never have one. Correlation recoveries gain
  `z` and the z summary columns. The article “Recovery summary columns”
  defines them and shows, on a grid with one to 100 trials per subject,
  intervals that cover the truth while the posterior is still mostly the
  prior ([\#16](https://github.com/GidonFrischkorn/bmmtools/issues/16)).

- [`summary()`](https://rdrr.io/r/base/summary.html) of a recovery
  reports how reliably a design measures individual differences, on
  subject rows: `reliability_true`, the squared correlation of the
  posterior means with the generating values, and `reliability_model`,
  which needs no truth and so is the number real data can report –
  `var(mean) / (var(mean) + mean(sd^2))` for posterior means and
  `1 - mean(se^2) / var(estimate)` for maximum-likelihood rows. Both are
  computed per replication on the link scale and averaged;
  `reliability_gap` is their paired difference, which shows whether the
  model’s own reliability can be trusted for that design. Each comes
  with a Monte Carlo standard error, and so now do the rates:
  `coverage_mcse` and `coverage_50_mcse` (binomial at the nominal mass,
  so a coverage of 100 % still has one; between replications on subject
  rows), `detected_mcse` and `sign_recovery_mcse`. The print shows both
  reliabilities when there are subject rows
  ([\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)).

- [`summary()`](https://rdrr.io/r/base/summary.html) of a recovery takes
  `precision`, a target width for the `ci_level` interval, and reports
  `precision_target`, the share of intervals no wider than it
  (`precision_met`) and that share’s Monte Carlo standard error. Targets
  are a table of `term`, `level` and `width` (optionally per
  `condition`), or a named vector for population rows
  (`precision = c(kappa = 1)`), and are read on each row’s own scale. On
  subject rows the share is over every subject interval – the chance
  that one participant’s interval is that narrow – with an MCSE between
  replications. [`summary()`](https://rdrr.io/r/base/summary.html) now
  refuses an argument it does not know instead of ignoring it
  ([\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)).

- [`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
  reads the smallest design of a grid that meets a target, such as
  `c(r_low = 0.8)` or `c(reliability_model = 0.8, precision_met = 0.8)`:
  the fewest trials (or any other grid column) at which the target is
  met, per number of subjects, and met at every larger value in the grid
  too, so noise that lets 30 trials pass and 100 fail does not
  answer 30. A design meets a target when the lower end of its 95 %
  Monte Carlo interval clears it – the Wilson bound for rates, so a
  perfect rate certifies 0.80 only from 16 replications on – and the
  answer says when the grid’s smallest design already met it, when the
  target was not reached, and when the point estimate meets it but the
  replications do not, with the number of replications a perfect rate
  would need. `coverage_check = TRUE` also requires population coverage
  within one MCSE of nominal. To support it, a grid summary now carries
  the grid’s design columns after `condition` (`n_subjects`, `n_trials`,
  …), and shows them in its print, and every summary a `ci_level` column
  ([\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)).

- The README and DESCRIPTION name both groups bmmtools serves: model
  developers and methodologists, and researchers planning a study. A new
  README section, “Planning a study”, shows how
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and [`summary()`](https://rdrr.io/r/base/summary.html) already answer
  how many subjects and trials a design needs
  ([\#14](https://github.com/GidonFrischkorn/bmmtools/issues/14)).

- A new article, “Recovering the EZ diffusion model on the standard
  grid”, reports a recovery study of the three-parameter `ezdm` under
  bmm 1.4.1: 20 or 50 subjects, 30, 100 or 300 trials, 10 replications
  each. It covers population values, between-subject SDs, subject
  parameters and the drift-boundary correlation. It also says how many
  trials a person-level correlation of 0.70, 0.80 or 0.90 needs. The
  article computes its Monte Carlo standard errors, reliabilities and
  that read-off by hand, as it was written before
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
  reported them
  ([\#17](https://github.com/GidonFrischkorn/bmmtools/issues/17)); a
  validation card will replace it
  ([\#21](https://github.com/GidonFrischkorn/bmmtools/issues/21)).

### Score recovery

- Every estimate now carries a central 50 % interval, `ci_low_50` and
  `ci_high_50`, beside the `ci_level` interval: the 25th and 75th
  percentiles of the draws, a Wald interval at `qnorm(0.75)` standard
  errors on `fit_ml(method = "optim")`, and a Fisher-z interval for the
  `point` correlation estimator. Recovery rows gain `covered_50`, and
  [`summary()`](https://rdrr.io/r/base/summary.html) of a recovery or a
  correlation recovery gains `coverage_50` and `ci_width_50`: the 95 %
  interval checks the tails of the posterior, the 50 % interval its
  centre. The mass is fixed and carried in the name, so it does not
  follow `ci_level`. An estimates tibble without the inner bounds still
  scores, with `coverage_50` `NA`.
  [`cross_check()`](https://www.gfrischkorn.org/bmmtools/reference/cross_check.md)
  keeps one interval.
- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  stores the 50 % interval in each cell’s file. A cell file written
  before it is re-extracted from its cached fit on the next run, without
  refitting;
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  reads such files with the inner columns `NA` and says how many there
  were.
- [`summary()`](https://rdrr.io/r/base/summary.html) of a recovery
  object and
  [`recovery_ccc()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_ccc.md)
  gain `calibration_intercept`, after `calibration_slope`: the intercept
  of the generating value regressed on the estimate, so that the two
  columns give the whole calibration line. It is read on the scale of
  the row, and at subject level the replications’ intercepts are
  averaged. It is `NA` wherever the slope is
  ([\#1](https://github.com/GidonFrischkorn/bmmtools/issues/1)).
- Printing a recovery summary shows a core set of columns (the row, `n`,
  `bias`, `rmse`, both coverages, `r`, `ccc` and the calibration
  columns) and names how many it hides;
  [`tibble::as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html)
  prints all of them. The summary itself still has every column. Tracked
  in [\#1](https://github.com/GidonFrischkorn/bmmtools/issues/1).
- Estimates, recovery rows and correlation estimates gain
  `post_mean_link` and `post_sd_link`, the posterior mean and SD of the
  draws on the link scale. They stay on the link scale whatever `scale`
  a recovery is scored on, because neither is invariant under a
  nonlinear link; `estimate` stays the posterior median. Maximum-
  likelihood rows carry the point estimate and its standard error, and
  `point` correlations `NA`. They are the groundwork for posterior
  z-scores and contraction in
  [`summary()`](https://rdrr.io/r/base/summary.html). A grid cell file
  without them is re-extracted from its cached fit on the next
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  run, without refitting;
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  reads it with `NA` and says so
  ([\#16](https://github.com/GidonFrischkorn/bmmtools/issues/16)).
- Recovery rows gain `z`, the posterior z-score
  `(post_mean_link - truth) / post_sd_link`, and `contraction`,
  `1 - post_sd_link^2 / prior_sd_link^2`, both on the link scale;
  [`summary()`](https://rdrr.io/r/base/summary.html) reports `z_mean`,
  `z_sd` and the mean `contraction`, with `z_mean_mcse` and `z_sd_mcse`,
  and its print shows the first three after `coverage_50`. Together they
  tell a posterior that covers the truth because the data located it
  from one that covers it because it never left a prior that already
  held it. The prior SD comes from the new `prior_sd` argument of
  [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  and
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md):
  a table, a fit with `sample_prior = "only"`, or a one-set
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md);
  `recovery_grid(prior_sd = "fit")` fits the prior once per distinct
  prior set and caches it, and `"analytic"` uses the new
  [`prior_sd_table()`](https://www.gfrischkorn.org/bmmtools/reference/prior_sd_table.md),
  which gives the prior SD in closed form for normal, logistic and
  Student t priors, their halves on standard deviations, and the
  exponential prior bmm puts on them.
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  reuses the table the grid scored with and takes `prior_sd` to replace
  it. Without a source, `contraction` is `NA`; subject rows and
  maximum-likelihood rows never have one. Correlation recoveries gain
  `z` and the z summary columns. The article “Recovery summary columns”
  defines them and shows, on a grid with one to 100 trials per subject,
  intervals that cover the truth while the posterior is still mostly the
  prior ([\#16](https://github.com/GidonFrischkorn/bmmtools/issues/16)).

### Simulate

- [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md),
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and
  [`recovery_component()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_component.md)
  gain `trial_design`, the per-trial variables a generator needs and the
  model does not hold, such as set sizes and non-target locations: a
  data frame shared by every subject, a data frame with an `id` column
  giving each subject its own trials, or a function of `n_trials` called
  once per subject under the seed. Each generator call receives its rows
  as a fourth argument, `trial_design`, and the same rows are bound into
  the data. Without it nothing changes: a generator written for 0.2.0 is
  called as before, and a seeded simulation gives the same data and the
  same cache key.
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) takes
  the design from its `data` for a model whose built-in generator reads
  one ([\#15](https://github.com/GidonFrischkorn/bmmtools/issues/15)).
- [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  has built-in generators for `mixture3p` and for `imm` in all three
  versions (`full`, `bsc`, `abc`). Both read the set size, the
  non-target locations and, for `imm`, the distances per trial from
  `trial_design`, and draw each trial with the weights bmm’s likelihood
  gives it.
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  knows their response range. `mixture3p`’s `thetat` and `thetant` have
  bmm’s `softmax` link, which has no inverse for one term: they reach a
  generator on the link scale, and
  [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md),
  [`recover_subjects()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md),
  [`cross_check()`](https://www.gfrischkorn.org/bmmtools/reference/cross_check.md),
  [`subject_table()`](https://www.gfrischkorn.org/bmmtools/reference/subject_table.md)
  and the correlation scorers keep them there under `scale = "natural"`
  with a message, where they used to stop with an error;
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`plot_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/plot_recovery.md)
  name those terms
  ([\#15](https://github.com/GidonFrischkorn/bmmtools/issues/15)).
- [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  has a built-in generator for `m3` in all three versions (`ss`, `cs`,
  `custom`). With numbers of options on the model, a subject has one row
  of category counts over `n_trials` trials; with `num_options` naming
  columns, those columns come from `trial_design` and each row is one
  trial. The custom version’s activation formulas exist only in the
  formula it is fitted with, so
  [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  gains `formula`, read by that generator alone;
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md),
  [`recovery_component()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_component.md)
  and [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md)
  pass on the formula they fit with. A generator you write never
  receives it and is called as before. Categories land in the columns
  `resp_cats` names however the activations or the numbers of options
  are ordered.
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  takes each row’s total as the ceiling of every category’s count
  ([\#15](https://github.com/GidonFrischkorn/bmmtools/issues/15)).
- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md)
  simulates a count model (`sdt_yn`, `sdt_mafc`, `ezdm`, and `m3` with
  numbers of options) with the trials each row of `data` holds. Before,
  its default generator gave every row as many trials as `data` had rows
  per subject: 2 for `sdt_yn` and 1 for `sdt_mafc` and `m3`, so **SBC
  results for these three models from 0.2.0 were computed on a smaller
  design than `data` described**, and `ezdm` could not run, with an
  error that blamed the prior. Rows may now hold different numbers of
  trials, such as 100 signal and 50 noise trials, and a count that
  cannot be simulated is an error before the prior is fitted. The
  per-trial models are unaffected: their simulated data sets are the
  same as in 0.2.0. For this,
  [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md),
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  and
  [`recovery_component()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_component.md)
  take an optional `trial_design` for these four models, one design row
  per row of data with its own number of trials (and, for `sdt_yn`, its
  stimulus); without one, nothing changes
  ([\#26](https://github.com/GidonFrischkorn/bmmtools/issues/26)).
- `coding = "contrast"` with the default contrasts
  ([`stats::contr.treatment`](https://rdrr.io/r/stats/contrast.html)),
  or any contrast matrix with column names, now recovers: the matrix’s
  column names made brms call the contrast `task2` where the truth says
  `task1`, and scoring stopped with “No term in `truth` matches an
  estimated parameter”. The column names are dropped, so the contrast is
  always `<task_col>1` … `<task_col>(k-1)`. Unnamed contrasts such as
  `bayestestR::contr.equalprior` were not affected
  ([\#1](https://github.com/GidonFrischkorn/bmmtools/issues/1)).

### bmm 1.4.1

- bmmtools now declares `bmm (>= 1.4.1)` in Suggests, the first CRAN
  release with the signal-detection models. Note what bmm 1.4.1 changed
  for `sdt_yn`: `criterion` is measured from the noise mean, and the
  criterion measured from the midpoint between the noise and signal
  means, which development builds of bmm called `criterion`, is now
  `bias`. A script written against such a build that simulates
  `c(d = , criterion = )` keeps running and simulates a different
  quantity; write `bias` to keep the old meaning
  ([\#30](https://github.com/GidonFrischkorn/bmmtools/issues/30)).
- bmmtools works with bmm 1.4.1, which offers `criterion` and `bias` of
  `sdt_yn()` and `sdt_rating()` as alternative parameterizations, of
  which a fit estimates one. It read both as free parameters, so
  [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  demanded a value for `bias` and
  [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md)
  wrote a formula bmm rejects. Now one member of each alternative group
  is free: the one `pars` names, or bmm’s default, `criterion`. Naming
  both is an error, and the other member appears in no truth table,
  formula or score.
  [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md)
  gains `pars`, whose names choose the member
  (`recovery_formula(sim$model, pars = sim$pars)`);
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md),
  the components and
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  in a grid follow each cell’s `pars`,
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) and
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  follow their formula (or
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)’s
  `start`), and a formula that estimates the other member is refused
  before anything is fitted. The `sdt_yn` adapter and density pass
  `bias` to bmm when it is the chosen member
  ([\#30](https://github.com/GidonFrischkorn/bmmtools/issues/30)).

### Running a study

- [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  keys a fit run without a `backend` on the Stan toolchain bmm actually
  uses: the `brms.backend` option if set, otherwise cmdstanr if it is
  installed, otherwise rstan. Before, it assumed rstan, so a fit bmm ran
  with CmdStan was keyed on the rstan version: a CmdStan upgrade did not
  invalidate it, and an rstan upgrade refitted it. **Every cache written
  without a `backend`, without the `brms.backend` option, and with
  cmdstanr installed is refitted once**, with a message naming the
  `toolchain` component; this includes
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  cells and the prior fit of
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) and
  [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md).
  A grid cell’s stored estimates carry its key too, so a grid whose fit
  files were deleted after it ran is refitted, not re-read. Calls that
  pass `backend`, or set the option, as every article and `data-raw/`
  script does, keep their keys
  ([\#24](https://github.com/GidonFrischkorn/bmmtools/issues/24)).
- The help page of
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  gains a section “Backend”,
  [`?sbc`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) points
  to it, and “Running a recovery study” a paragraph: use cmdstanr for
  grids and SBC. Under rstan every fit compiles its model again (19–23 s
  per fit, measured for a small `mixture2p` grid); cmdstanr compiles
  once and reuses the executable, and
  `options(cmdstanr_write_stan_file_dir = )` keeps it across R sessions
  ([\#18](https://github.com/GidonFrischkorn/bmmtools/issues/18)).
- “Running a recovery study” gains a section on a combined design: one
  grid that recovers population intercepts, a contrast-coded task
  effect, between-subject SDs, correlated subject values and their
  correlations, reported as one table per estimand family, from 20
  sampled fits of `mixture2p`
  ([\#1](https://github.com/GidonFrischkorn/bmmtools/issues/1)).

### Comparing implementations

- A benchmark module compares implementations of a model on the same
  data:
  [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)
  runs them interleaved (A, B, A, B) and returns one row per run,
  [`benchmark_metrics()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_metrics.md)
  measures a single fit, and
  [`benchmark_compile()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_compile.md)
  times a forced compile on its own. Compile time and sampling time are
  kept apart, and every rate divides by seconds summed over chains
  rather than by wall time, which would make the same fit look cheaper
  on more cores: a run reports `us_per_gradient` (the median over chains
  of chain sampling time over that chain’s leapfrog steps) and ESS per
  chain-second for bulk and tail, over the post-warmup phase and over
  warmup plus sampling.
  [`summary()`](https://rdrr.io/r/base/summary.html) reports the spread
  beside the centre per implementation, and the ratio between
  implementations as a geometric mean of per-pair ratios with a t
  interval on the logs – never a bare quotient. No benchmark fit is
  cached, so none can be served to a recovery grid
  ([\#4](https://github.com/GidonFrischkorn/bmmtools/issues/4)).

### Validating a model (experimental)

- A validation of a bmm model is now one plan and one run.
  [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  resolves everything a validation needs before anything is fitted: the
  generating values, a grid of designs with its replications, the
  sampler budget, the design point and prior of the simulation-based
  calibration, the prior-check layout, an optional reference
  implementation, the criteria, the seed, the owner and a version, with
  a content hash that changes only when what is planned changes.
  [`validation_defaults()`](https://www.gfrischkorn.org/bmmtools/reference/validation_defaults.md)
  holds the values a plan fills from; entries ship for `mixture2p` and
  `ezdm`, and a model without one needs `pars`.
  [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  runs the stages in order (run record, prior predictive check, SBC,
  recovery grid, computation, identifiability, individual differences,
  agreement) into one directory, each cached under its own folder. A
  rerun reads every stage whose inputs did not change, a stage that
  fails is recorded with its message while the others run, and stages
  that do not exist yet (data requirements, model recovery, posterior
  checks) are listed as not run with their issue. The result keeps every
  stage’s own object and adds
  [`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md),
  every number a card prints with its Monte Carlo standard error,
  [`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md),
  each criterion in words with its value and verdict, and a headline
  that says “validated” only with the plan version beside it.
  [`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md)
  flags the numbers that moved between two runs by more than their Monte
  Carlo error
  ([\#21](https://github.com/GidonFrischkorn/bmmtools/issues/21),
  [\#9](https://github.com/GidonFrischkorn/bmmtools/issues/9)).
- The six validation functions above are experimental, and their help
  pages say so: no validation card has been made with them yet, so their
  arguments, the stages a run holds and the shape of its result can
  still change.

### Infrastructure and documentation

- The R-CMD-check workflow now checks bmmtools against both released bmm
  and bmm’s `develop` branch (weekly on a schedule, and on every push
  and pull request), and installs SBC so `test-sbc.R`’s 47
  previously-skipped tests run on the runner. Signal-detection tests
  guard per model with the new `skip_if_no_bmm_model()`, replacing
  `skip_if_no_bmm_sdt()`, which only ever checked for `sdt_yn`. Tracked
  in [\#7](https://github.com/GidonFrischkorn/bmmtools/issues/7).
- The README states what bmmtools reads off a fitted bmm model beyond
  its exported API (`$links`, `$fixed_parameters`, `$resp_vars`,
  `$other_vars`, and the generator adapters), and why a bmm parameter
  rename can break an adapter. Tracked in
  [\#10](https://github.com/GidonFrischkorn/bmmtools/issues/10).

### Known limitations

- A grid cell is not reproducible from its `seed` alone. Two runs of the
  same `ezdm` grid with the same `seed` simulated identical data and
  passed the same sampler seed, but gave different chains: estimates
  differed by up to 0.036, and 2 of 360 population interval verdicts
  changed. The likely cause, not yet confirmed, is that bmm draws the
  initial values from R’s random number generator, which
  [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  does not seed. A cached fit is read back as it was; a refit is a new
  draw.

## bmmtools 0.2.0

### Simulate

- `simulate_recovery(coding = "contrast")` and
  `recovery_grid(coding = "contrast")` generate a task design as an
  intercept and a contrast rather than as cell means, with `contrasts`
  taking any contrast matrix — a design’s own, or one of `bayestestR`’s
  equal-prior codings. The truth is transformed with the design, so the
  intercept and the effect have true values, true SDs and a true
  correlation matrix of their own, and
  `recovery_formula(coding = "contrast")` writes the matching formula.
  `contrasts` is deliberately not an argument of
  [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md):
  a factor’s contrast matrix reaches brms through the data, not through
  the formula.
- `"effect"` joins the `level` vocabulary of
  [`extract_estimates()`](https://www.gfrischkorn.org/bmmtools/reference/extract_estimates.md),
  [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  and
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md),
  so a contrast coefficient can be scored on its own, away from the
  intercept it shares a parameter with. It is kept on the link scale, as
  `"sd"` is.
- A generator and a density adapter for bmm’s censored-shifted Wald
  (`cswald`), both the `simple` and the `crisk` version, bringing the
  adapter table to seven models.
  [`bmm::rcswald()`](https://venpopov.com/bmm/reference/cswald_dist.html)
  takes the boundary separation of the diffusion it draws from, while
  the `simple` version’s own `bound` is the distance from an unbiased
  start to one boundary, so the adapter converts between them: generated
  data profiles back to the model’s `bound`, not to twice it.

### Running a study

- [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
  records the machine and the toolchain a study ran on — R version,
  platform, host, cores, CPU model, memory, the installed versions of
  bmm, brms, cmdstanr, posterior and bmmtools, and the CmdStan version —
  as one row, so a runtime table can say what the times it reports were
  measured on. It never errors: a field whose source is missing on the
  platform is `NA`.

- [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  rebuilds what
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  returned from the files it left behind, without fitting anything and
  without reading a fit. The per-cell sidecars hold everything that was
  scored, so a study can run on a server and be assembled on a laptop
  that has neither the fits nor the versions of bmm, brms and Stan that
  produced them. It is a reader, not a resume: it checks neither the
  cache key nor the version, and a resume is still rerunning the
  identical call in the same directory. `scale`, `levels` and
  `correlations` re-score the stored rows, so a grid run on the link
  scale can be read again on the natural one.

- `recovery_grid(convergence = )` gives
  [`check_convergence()`](https://www.gfrischkorn.org/bmmtools/reference/check_convergence.md)
  its thresholds, checked before any cell runs. The gate is computed
  once per cell and its whole diagnostics row is stored in the cell’s
  sidecar, so `attr(x, "cells")` now carries `max_rhat`, `min_ess_bulk`,
  `min_ess_tail`, `n_divergent`, `n_max_treedepth`, `n_variables` and
  `failed`, together with `fit_seconds`, `chains`, `iter` and `threads`
  — all of it without reading a fit. `elapsed` keeps its meaning: how
  long the cell took in this run, read time included, while
  `fit_seconds` is how long the fit itself took.

- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  writes `<dir>/grid.rds`, the record of what the grid was called with,
  which is what
  [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  reads. A directory reused for a different design has its record
  rewritten, with a message naming what differs.

- [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  records how long the fit took. The time is written to
  `<file>.meta.rds` beside the fit and comes back in the
  `bmmtools_cache` attribute as `seconds`, including when the call
  reused a cached fit, so a resumed study still reports the time each
  fit once took rather than the time it took to read it. The time is
  deliberately not part of the cache key: a key component that changed
  with every run would differ from every stored key and refit
  everything. A fit cached before this release has no meta file and
  reports `NA`.

### Comparing estimators

- [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  estimates a model subject by subject with no pooling and returns the
  estimates in the same tibble shape a hierarchical fit gives, so
  [`recover_subjects()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  can score both against one truth. It optimises bmm’s own generated
  likelihood through `algorithm = "laplace"` and re-implements no model.
  Flat priors are the default, so the mode is a maximum-likelihood
  estimate rather than a penalised one; `prior = "default"` keeps bmm’s
  priors. It exists to measure what hierarchical estimation buys, not to
  recommend maximum likelihood for inference.

- `fit_ml(method = "optim")` is a second route to the same estimates,
  maximising bmm’s R density for the model directly with
  [`optim()`](https://rdrr.io/r/stats/optim.html) and taking its
  interval from the Hessian (`ci_method = "wald"`). It needs no compiler
  and no Stan, which makes it the route that runs anywhere, and it
  optimises each subject independently, so one subject at a boundary
  cannot stall the rest. It is capped at the models bmmtools carries a
  density for — the same seven the simulation adapters cover — and `nll`
  supplies one for anything else. Measured against the Stan route on 40
  subjects of `mixture2p`: the same estimates to Monte Carlo error,
  standard errors agreeing to a mean ratio of 1.000, and the same
  `coverage` and `calibration_slope` to three decimals, in 0.35 s
  against 8 s.

- With `method = "stan"`, the default,
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  runs **one** fit for the whole data set rather than one per subject.
  Under `p ~ 0 + id` the log posterior is a sum of per-subject terms, so
  the joint mode is the vector of per-subject modes; this was checked
  against independent optimisation of bmm’s own density and agreed to
  3e-06 on the link scale.

- A subject whose estimate leaves a finite range on the link scale, or
  whose optimiser reports failure on the `optim` route, is reported with
  `estimate = NA` and `converged = FALSE`, never dropped: the recovery
  metrics drop incomplete pairs silently, so dropping would score
  maximum likelihood on the easiest subjects and the hierarchical fit on
  all of them. `attr(x, "ml_cells")` and
  [`print()`](https://rdrr.io/r/base/print.html) carry the per-subject
  counts.

- `recovery_grid(ml = TRUE)` fits every cell subject by subject as well,
  on the same simulated data, and scores both estimators against one
  truth at the subject level, so the shrinkage comparison can be read
  over a whole design rather than one data set. A Stan-route ML fit is
  cached beside the cell’s other files; either route’s rows go into the
  sidecar with the request that made them, and a resume reads them back
  without refitting. A cell whose ML fit fails keeps its hierarchical
  rows and is named in a warning, with the per-cell record in
  `attr(x, "ml_cells")`. `ml = list(...)` passes arguments to
  [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md),
  so `ml = list(method = "optim")` runs the whole design without a
  compiler. The sidecar records which route made its rows and a resume
  that asks for the other one refits.

- A new article, “Hierarchical estimation against subject-wise maximum
  likelihood”, runs the comparison end to end on `mixture2p`: one data
  set fitted both ways and scored against one truth, then the same
  contrast over a grid of trial counts. It is where the estimator table
  of “Recovery summary columns” stops being a conjugate toy.

- Recovery objects carry an `estimator` column, and
  [`summary()`](https://rdrr.io/r/base/summary.html) groups by it. Two
  estimators of the same parameter — a hierarchical posterior and a
  subject-wise maximum-likelihood fit, say — can be bound together and
  scored against one truth without being pooled into a single bias and
  RMSE.
  [`extract_estimates()`](https://www.gfrischkorn.org/bmmtools/reference/extract_estimates.md)
  gains an `estimator` argument (default `"bayes"`), and a hand-built
  estimates tibble may carry the column itself.

- `plot_recovery(color_by = "estimator", annotate = TRUE)` labels each
  panel once per estimator instead of refusing to annotate it.

- [`recover_subjects()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  warns when two estimators were not scored on the same subjects,
  because the metrics drop incomplete pairs in silence and the rows
  would otherwise not be comparable.

#### Breaking

- [`summary()`](https://rdrr.io/r/base/summary.html) on a recovery
  object now returns its rows in the order the estimates arrived rather
  than sorted by term, so that adding a second estimator does not
  reshuffle the rows of the first. A summary of one estimator holds the
  same numbers as before, in a different order.
- `estimator` is a required column of the recovery contract, so a
  `bmmtools_recovery` object saved by 0.1.0 no longer satisfies it.
  Restore one with `dplyr::mutate(old, estimator = "bayes")`. Objects
  built by
  [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md),
  [`recover_subjects()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  and
  [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  are filled automatically and are unaffected.

### Score recovery

- [`summary()`](https://rdrr.io/r/base/summary.html) reports `mae`, the
  mean absolute error, beside `rmse`. The two differ in how much one
  badly recovered subject moves them, which is worth seeing rather than
  inferring.
- Population and effect rows gain `detected`, the share of intervals
  that exclude zero, and `sign_recovery`, the share that exclude zero
  *and* fall on the side of it the truth is on. At a true value of zero
  `sign_recovery` is `NA`, because zero has no sign, and `detected` is
  then a false-positive rate rather than power — a page reporting them
  has to say which of the two a row is. Subject rows carry both columns
  as `NA`.

## bmmtools 0.1.0

First release. bmmtools validates cognitive measurement models fitted
with bmm: one engine — simulate, fit, score — and a scorer per question.

### Simulate

- [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  turns a bmm model and population values on the link scale into a data
  set and the truth that produced it. Subject values can be correlated
  (`cors`) and drawn together with observed covariates (`covariates`);
  `pars`, `sds` and `cors` may be functions evaluated under the seed.
  `tasks` and `task_col` give every subject every task, so each free
  parameter has one value per task under the term `kappa_task1`, brms’s
  name for the cell mean. The truth lists the population values, the
  between-subject SDs, every correlation pair, the subject values and
  the covariates.
- [`cors_from_factors()`](https://www.gfrischkorn.org/bmmtools/reference/cors_from_factors.md)
  builds a correlation matrix from factor loadings.
- [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md)
  writes the formula a recovery study needs: a random intercept over
  `id` for every free parameter, correlated across parameters with
  `re_cor = "all"`, within each parameter’s tasks with
  `re_cor = "within"`. With `task_col` it writes cell-means formulas
  such as `kappa ~ 0 + task + (0 + task || id)`.
- [`recovery_component()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_component.md)
  and
  [`simulate_components()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_components.md)
  simulate several models for the same simulated people, so parameters
  of different models can be correlated. The subject values of all
  components and the covariates are one multivariate normal draw, and
  terms are prefixed with the component name.
- Six generator adapters ship — `sdt_yn`, `sdt_mafc`, `ezdm`, `ddm`,
  `mixture2p` and `sdm` — and a model without one works the same way
  once you supply `generator`.

### Fit and run a study

- [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  fits once and refits only when something that determines the fit
  changes. The key covers the formula, data, model, prior, seed, sampler
  settings, backend and the installed versions of bmm, brms and the Stan
  toolchain, and the message names what changed.
- [`fit_components()`](https://www.gfrischkorn.org/bmmtools/reference/fit_components.md)
  fits each component of a set on its own, with an optional prior per
  component.
- [`check_convergence()`](https://www.gfrischkorn.org/bmmtools/reference/check_convergence.md)
  summarises rhat, bulk and tail ESS, divergent transitions and
  tree-depth hits into one row and a pass verdict. A fit that fails is
  still scored, and the verdict travels with the estimates as the
  `converged` column.
- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  runs the loop over a design grid of subjects, trials and replications:
  one durable file per cell, a resume that needs no temporary state, a
  smoke mode, a preflight fit that catches a compile error before any
  cell runs, and cells ordered so the first completed block spans the
  design. Each cell writes a sidecar holding everything scored from the
  fit, so a resume can read the sidecars and the fits can be deleted.
  Grid columns set population values, SDs, task terms and correlations
  per row, and `model`, `formula`, `pars`, `sds` and `cors` may be
  functions of the row. A list of components as `model` simulates one
  set per cell and fits every component separately.

### Score recovery

- [`extract_estimates()`](https://www.gfrischkorn.org/bmmtools/reference/extract_estimates.md)
  returns the population- and subject-level estimates of a fit as a
  tibble; `level = "sd"` and `level = "cor"` add the between-subject
  standard deviations and correlations on the link scale, with
  correlations named `kappa__thetat` whichever order brms used.
- [`extract_subject_draws()`](https://www.gfrischkorn.org/bmmtools/reference/extract_subject_draws.md)
  returns the per-draw subject values as an array of iterations, chains,
  subjects and parameters.
- [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  and
  [`recover_subjects()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  score estimates against the generating values, on the natural scale by
  default. `recover(level = c("population", "sd"))` also scores the SDs,
  always on the link scale.
- [`summary()`](https://rdrr.io/r/base/summary.html) of a recovery
  reports bias, RMSE, credible-interval coverage, interval width and
  correlations, including Lin’s concordance with a 95% interval, its
  accuracy factor, the scale and location shifts, a calibration slope
  and the spread of the generating values. At subject level the
  concordance is pooled across replications on Lin’s Z scale; the
  geometric-mean pooling of the scale shift and slope has not been
  checked by simulation.
- [`extract_correlations()`](https://www.gfrischkorn.org/bmmtools/reference/extract_correlations.md)
  estimates between-subject correlations three ways — the model’s own
  group-level correlation, the per-draw correlation across subjects, and
  the correlation of posterior means — and
  [`recover_correlations()`](https://www.gfrischkorn.org/bmmtools/reference/recover_correlations.md)
  scores them against both the generating correlation and the one the
  simulated subjects actually had. Its
  [`summary()`](https://rdrr.io/r/base/summary.html) adds the rate at
  which intervals exclude zero, as a false-positive rate or as power.
  Across separate fits these correlations are attenuated by the
  reliabilities of both estimates, and the documentation says which
  routes are not.
- [`subject_table()`](https://www.gfrischkorn.org/bmmtools/reference/subject_table.md)
  puts true and estimated subject values side by side, one row per
  subject, for a simulation and its fit or for a whole grid. It is the
  input for a structural equation model of true against estimated
  values.
- [`recovery_ccc()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_ccc.md)
  computes the same concordance columns for any pair of vectors.
- [`inverse_link()`](https://www.gfrischkorn.org/bmmtools/reference/inverse_link.md)
  transforms values from the link scale for the twelve links bmm uses.

### Prior predictive checks

- [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  samples from the prior only and summarises the prior-predictive draws
  on the scale of the response: floor and ceiling rates, a quantile
  profile, or a statistic you write yourself. Several prior sets can be
  compared in one call.

### Correctness

- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) runs
  simulation-based calibration for a bmm model: it fits the prior once,
  turns its draws into data sets, fits each of them, and returns the SBC
  package’s own `SBC_results`, so
  [`SBC::plot_rank_hist()`](https://hyunjimoon.github.io/SBC/reference/plot_rank_hist.html)
  and the rest apply unchanged. `level` picks which draws are ranked —
  the population parameters, the between-subject SDs, their
  correlations, and with `level = "subject"` the subject-level draws,
  one per subject and varying parameter. Whatever is ranked, everything
  the formula implies is always drawn from the prior and simulated from,
  because the ranks are uniform only when the data come from the joint
  prior.
- `sbc(generator =)` lifts the restriction on `formula`. The function
  receives every `b_`, `sd_`, `cor_` and `r_` draw of the prior fit as
  one named vector, under the fit’s own draw names, and returns the data
  frame to fit, so any formula works and the truth names equal the draw
  names by construction.
- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) says
  what went wrong. When a prior draw is one the model cannot generate
  from, the error names the simulation and what that draw held. When any
  fit exceeds bmmtools’ rhat 1.05 or falls below SBC’s rank-ESS 0.5, one
  warning reports both counts and names SBC’s stricter rhat.
- [`cross_check()`](https://www.gfrischkorn.org/bmmtools/reference/cross_check.md)
  compares a fit’s estimates with a reference — a closed form such as
  [`bmm::sdt_d()`](https://venpopov.com/bmm/reference/SDTdist.html),
  another implementation, or published values — and returns `bias`,
  whether the fit’s interval covers the reference and whether the two
  intervals overlap, in the same tibble shape the other scorers return.
  The reference is a comparison, not a truth, and the documentation says
  so.

### Plots

- [`plot_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/plot_recovery.md)
  plots estimates against generating values, one panel per parameter,
  with credible intervals and a line at equality, and with
  `annotate = TRUE` labels each panel with r and the concordance. It is
  a generic and also plots a correlation recovery, coloured by
  estimator, and a cross-check, with the reference on x.
- [`plot_prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/plot_prior_check.md)
  plots prior-predictive draws against the observed data.

### Data, documentation and infrastructure

- `recovery_mixture2p` and `prior_check_sdt_yn` are example results, so
  the examples run without Stan.
- A pkgdown website with six articles:
  <https://www.gfrischkorn.org/bmmtools/>.
- A hex logo, `man/figures/logo.png`.
- DESCRIPTION carries `Remotes: hyunjimoon/SBC`, so `pak` and `remotes`
  resolve the SBC entry in Suggests; SBC is not on CRAN.
- Licensed under GPL (\>= 2), compatible with bmm’s GPL-2.
- The signal-detection adapters resolve bmm’s `rsdt_yn()`,
  `rsdt_mafc()`, `dsdt_yn()` and `dsdt_mafc()` by name at call time. No
  released bmm exports them, so a literal
  [`bmm::rsdt_yn()`](https://venpopov.com/bmm/reference/sdt_yn_dist.html)
  made `R CMD check` report a missing object wherever a released bmm was
  installed. Behaviour is unchanged where the functions exist, and an
  absent one is now a named error rather than R’s bare “not an exported
  object”.

### Known limitations

- bmm’s default prior on the group-level SD of a log-link parameter such
  as `kappa` is wide enough that
  [`bmm::rmixture2p()`](https://venpopov.com/bmm/reference/mixture2p_dist.html)
  can fail on draws from it, so
  [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) on
  `mixture2p` needs a prior given explicitly. The walkthrough article
  shows one.
- [`cross_check()`](https://www.gfrischkorn.org/bmmtools/reference/cross_check.md)
  takes one fit and compares at the population level; `"sd"` and `"cor"`
  references, and a list of fits, are not supported.
- `subjects = "fixed"` is an error for component sets.
