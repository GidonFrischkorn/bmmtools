# Package index

## About bmmtools

- [`bmmtools`](https://www.gfrischkorn.org/bmmtools/reference/bmmtools-package.md)
  [`bmmtools-package`](https://www.gfrischkorn.org/bmmtools/reference/bmmtools-package.md)
  : bmmtools: validate cognitive measurement models fitted with bmm

## Simulate

Data sets and the truth that produced them.

- [`simulate_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_recovery.md)
  : Simulate data from a bmm model with known parameters
- [`cors_from_factors()`](https://www.gfrischkorn.org/bmmtools/reference/cors_from_factors.md)
  : Build a correlation matrix from factor loadings
- [`recovery_formula()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_formula.md)
  : The default recovery formula: every free parameter gets a random
  intercept
- [`recovery_component()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_component.md)
  : Describe one model of a multi-model simulation
- [`simulate_components()`](https://www.gfrischkorn.org/bmmtools/reference/simulate_components.md)
  : Simulate several models for the same simulated people

## Fit and run a study

Cached fitting, the convergence gate and the design grid.

- [`fit_cached()`](https://www.gfrischkorn.org/bmmtools/reference/fit_cached.md)
  : Fit a bmm model once and reuse it while nothing has changed
- [`fit_components()`](https://www.gfrischkorn.org/bmmtools/reference/fit_components.md)
  : Fit every component of a simulation set, each on its own
- [`fit_ml()`](https://www.gfrischkorn.org/bmmtools/reference/fit_ml.md)
  : Subject-wise maximum likelihood estimates of a bmm model
- [`check_convergence()`](https://www.gfrischkorn.org/bmmtools/reference/check_convergence.md)
  : Check whether a fit passes the convergence gate
- [`recovery_grid()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_grid.md)
  : Run a parameter-recovery grid
- [`design_check()`](https://www.gfrischkorn.org/bmmtools/reference/design_check.md)
  : Check whether a study design recovers the effects of interest
- [`grid_tasks()`](https://www.gfrischkorn.org/bmmtools/reference/grid_tasks.md)
  : Split a grid's cells into tasks for separate processes
- [`grid_processes()`](https://www.gfrischkorn.org/bmmtools/reference/grid_processes.md)
  : Find, and optionally stop, the processes a grid or validation left
- [`collect_grid()`](https://www.gfrischkorn.org/bmmtools/reference/collect_grid.md)
  : Read a finished recovery grid from its cell files
- [`run_info()`](https://www.gfrischkorn.org/bmmtools/reference/run_info.md)
  : The machine and package versions this session runs on

## Score recovery

Estimates against generating values, per fit and per parameter.

- [`recover()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  [`recover_subjects()`](https://www.gfrischkorn.org/bmmtools/reference/recover.md)
  : Score parameter recovery against known generating values
- [`summary(`*`<bmmtools_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_recovery.md)
  [`summary(`*`<bmmtools_recovery_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_recovery.md)
  : Summarise a recovery object into per-parameter metrics
- [`smallest_design()`](https://www.gfrischkorn.org/bmmtools/reference/smallest_design.md)
  : Find the smallest design that meets a target
- [`format(`*`<bmmtools_smallest_design>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_smallest_design.md)
  [`print(`*`<bmmtools_smallest_design>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_smallest_design.md)
  : Print the read-off as sentences
- [`recovery_ccc()`](https://www.gfrischkorn.org/bmmtools/reference/recovery_ccc.md)
  : Concordance between recovered and generating values
- [`prior_sd_table()`](https://www.gfrischkorn.org/bmmtools/reference/prior_sd_table.md)
  : Prior standard deviations from a fit's priors
- [`extract_estimates()`](https://www.gfrischkorn.org/bmmtools/reference/extract_estimates.md)
  : Extract a tidy table of parameter estimates from a fit
- [`recover_correlations()`](https://www.gfrischkorn.org/bmmtools/reference/recover_correlations.md)
  : Score recovered correlations against the generating ones
- [`summary(`*`<bmmtools_cor_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_cor_recovery.md)
  [`summary(`*`<bmmtools_cor_recovery_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_cor_recovery.md)
  : Summarise a correlation recovery into per-pair metrics
- [`extract_correlations()`](https://www.gfrischkorn.org/bmmtools/reference/extract_correlations.md)
  : Extract between-subject correlations from a fit
- [`extract_subject_draws()`](https://www.gfrischkorn.org/bmmtools/reference/extract_subject_draws.md)
  : Extract subject-level posterior draws as an array
- [`subject_table()`](https://www.gfrischkorn.org/bmmtools/reference/subject_table.md)
  : True and estimated subject values, one row per subject
- [`inverse_link()`](https://www.gfrischkorn.org/bmmtools/reference/inverse_link.md)
  : Transform values from the link scale to the natural scale

## Prior predictive checks

What the priors imply on the observable scale.

- [`prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/prior_check.md)
  : Check what the priors say the data should look like
- [`summary(`*`<bmmtools_prior_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_prior_check.md)
  [`summary(`*`<bmmtools_prior_check_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_prior_check.md)
  : Compare prior sets on the observable scale

## Correctness

Estimates against what is already known.

- [`cross_check()`](https://www.gfrischkorn.org/bmmtools/reference/cross_check.md)
  : Compare a fit's estimates with a reference
- [`summary(`*`<bmmtools_cross_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_cross_check.md)
  [`summary(`*`<bmmtools_cross_check_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_cross_check.md)
  : Summarise a cross-check into per-parameter metrics
- [`sbc()`](https://www.gfrischkorn.org/bmmtools/reference/sbc.md) :
  Check that a model's implementation is calibrated

## Validate a model

One plan per model, run stage by stage into a directory, judged against
criteria printed beside every verdict.

- [`validation_plan()`](https://www.gfrischkorn.org/bmmtools/reference/validation_plan.md)
  **\[experimental\]** : Plan the validation of a bmm model
- [`validation_defaults()`](https://www.gfrischkorn.org/bmmtools/reference/validation_defaults.md)
  **\[experimental\]** : Validation defaults for a model
- [`write_plan()`](https://www.gfrischkorn.org/bmmtools/reference/write_plan.md)
  [`read_plan()`](https://www.gfrischkorn.org/bmmtools/reference/write_plan.md)
  : Write a validation plan to a file and read it back
- [`run_validation()`](https://www.gfrischkorn.org/bmmtools/reference/run_validation.md)
  **\[experimental\]** : Run a validation plan
- [`card_numbers()`](https://www.gfrischkorn.org/bmmtools/reference/card_numbers.md)
  **\[experimental\]** : The numbers of a validation, one per row
- [`card_guidance()`](https://www.gfrischkorn.org/bmmtools/reference/card_guidance.md)
  **\[experimental\]** : What each design of a validation supports
- [`rejudge_validation()`](https://www.gfrischkorn.org/bmmtools/reference/rejudge_validation.md)
  **\[experimental\]** : Judge a stored validation result with the
  installed bmmtools
- [`verdict_table()`](https://www.gfrischkorn.org/bmmtools/reference/verdict_table.md)
  **\[experimental\]** : The verdict of every stage against the plan's
  criteria
- [`compare_validations()`](https://www.gfrischkorn.org/bmmtools/reference/compare_validations.md)
  **\[experimental\]** : Compare the numbers of two validations
- [`render_card()`](https://www.gfrischkorn.org/bmmtools/reference/render_card.md)
  **\[experimental\]** : Render the validation card of a result
- [`write_card_summary()`](https://www.gfrischkorn.org/bmmtools/reference/write_card_summary.md)
  **\[experimental\]** : Write the summary of a validation card as JSON
- [`write_explorer_data()`](https://www.gfrischkorn.org/bmmtools/reference/write_explorer_data.md)
  **\[experimental\]** : Write the data of a recovery grid's cell
  explorer as JSON

## Posterior checks

PSIS-LOO’s Pareto k, power-scaling prior sensitivity and posterior
predictive p-values of one fit, as tidy tables.

- [`check_loo()`](https://www.gfrischkorn.org/bmmtools/reference/check_loo.md)
  **\[experimental\]** : Pareto k of PSIS-LOO for one fit
- [`check_prior_sensitivity()`](https://www.gfrischkorn.org/bmmtools/reference/check_prior_sensitivity.md)
  **\[experimental\]** : Power-scaling prior sensitivity of one fit
- [`check_pp()`](https://www.gfrischkorn.org/bmmtools/reference/check_pp.md)
  **\[experimental\]** : Posterior predictive p-values of one fit

## Benchmark

What an implementation costs, in units that name their phase.

- [`benchmark()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark.md)
  : Compare implementations on the same data, in interleaved runs
- [`benchmark_metrics()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_metrics.md)
  : Measure one fit: compile, per-chain time, ESS per second, gradient
  cost
- [`benchmark_compile()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_compile.md)
  : Time the compile step on its own
- [`summary(`*`<bmmtools_benchmark>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/summary.bmmtools_benchmark.md)
  : Spread beside the centre, and the ratio with an interval
- [`benchmark_model()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_model.md)
  **\[experimental\]** : Benchmark one model on a fixed design
- [`benchmark_gate()`](https://www.gfrischkorn.org/bmmtools/reference/benchmark_gate.md)
  **\[experimental\]** : Judge the current code against the published
  one
- [`write_benchmark_record()`](https://www.gfrischkorn.org/bmmtools/reference/write_benchmark_record.md)
  **\[experimental\]** : Write a benchmark record where a card site can
  publish it

## Plot

- [`plot_recovery()`](https://www.gfrischkorn.org/bmmtools/reference/plot_recovery.md)
  : Plot recovered estimates against their generating values
- [`plot_design()`](https://www.gfrischkorn.org/bmmtools/reference/plot_design.md)
  : Plot recovery across the designs of a grid
- [`plot_prior_check()`](https://www.gfrischkorn.org/bmmtools/reference/plot_prior_check.md)
  : Plot what the priors say the data should look like

## Example objects

Precomputed results, so examples run without Stan.

- [`recovery_mixture2p`](https://www.gfrischkorn.org/bmmtools/reference/recovery_mixture2p.md)
  : Example recovery object: a mixture2p grid
- [`prior_check_sdt_yn`](https://www.gfrischkorn.org/bmmtools/reference/prior_check_sdt_yn.md)
  : Example prior check: two priors for sdt_yn

## Object methods

Printing, subsetting and dplyr support for the result classes.

- [`format(`*`<bmmtools_design_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/design_check_methods.md)
  [`print(`*`<bmmtools_design_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/design_check_methods.md)
  [`plot(`*`<bmmtools_design_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/design_check_methods.md)
  : Print and plot a design check
- [`format(`*`<bmmtools_cor_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_cor_recovery.md)
  [`print(`*`<bmmtools_cor_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_cor_recovery.md)
  [`print(`*`<bmmtools_cor_recovery_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_cor_recovery.md)
  : Format and print a correlation recovery
- [`format(`*`<bmmtools_cross_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_cross_check.md)
  [`print(`*`<bmmtools_cross_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_cross_check.md)
  [`format(`*`<bmmtools_cross_check_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_cross_check.md)
  [`print(`*`<bmmtools_cross_check_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_cross_check.md)
  : Format and print a cross-check
- [`format(`*`<bmmtools_ml>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_ml.md)
  [`print(`*`<bmmtools_ml>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_ml.md)
  : Format and print subject-wise ML estimates
- [`format(`*`<bmmtools_prior_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_prior_check.md)
  [`print(`*`<bmmtools_prior_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_prior_check.md)
  [`print(`*`<bmmtools_prior_check_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_prior_check.md)
  : Format and print a prior check
- [`format(`*`<bmmtools_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_recovery.md)
  [`print(`*`<bmmtools_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_recovery.md)
  [`print(`*`<bmmtools_recovery_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_recovery.md)
  : Format and print a recovery object
- [`format(`*`<bmmtools_smallest_design>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_smallest_design.md)
  [`print(`*`<bmmtools_smallest_design>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_smallest_design.md)
  : Print the read-off as sentences
- [`format(`*`<bmmtools_validation>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_validation.md)
  [`print(`*`<bmmtools_validation>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_validation.md)
  : Format and print a validation result
- [`format(`*`<bmmtools_validation_plan>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_validation_plan.md)
  [`print(`*`<bmmtools_validation_plan>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/format.bmmtools_validation_plan.md)
  : Format and print a validation plan
- [`` `[`( ``*`<bmmtools_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/sub-.bmmtools_recovery.md)
  : Subset a recovery object
- [`` `[`( ``*`<bmmtools_cor_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/sub-.bmmtools_cor_recovery.md)
  : Subset a correlation-recovery object
- [`` `[`( ``*`<bmmtools_cross_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/sub-.bmmtools_cross_check.md)
  : Subset a cross-check object
- [`` `[`( ``*`<bmmtools_prior_check>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/sub-.bmmtools_prior_check.md)
  : Subset a prior-check object
- [`` `[`( ``*`<bmmtools_ml>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/sub-.bmmtools_ml.md)
  : Subset an ML estimates object
- [`` `[`( ``*`<bmmtools_benchmark>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/sub-.bmmtools_benchmark.md)
  : Subset a benchmark
- [`print(`*`<bmmtools_benchmark>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/print.bmmtools_benchmark.md)
  [`print(`*`<bmmtools_benchmark_summary>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/print.bmmtools_benchmark.md)
  : Print a benchmark or its summary
- [`dplyr_reconstruct(`*`<bmmtools_benchmark>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/dplyr_reconstruct.bmmtools_benchmark.md)
  : Keep the class only while the contract holds
- [`dplyr_reconstruct(`*`<bmmtools_recovery>`*`)`](https://www.gfrischkorn.org/bmmtools/reference/dplyr_reconstruct.bmmtools_recovery.md)
  : Keep the class only while the contract holds
