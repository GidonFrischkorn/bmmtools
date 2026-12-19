# validation_plan(): a declarative plan of one model's validation
# (Milestone 26, D79-D85).
#
# The plan fits nothing. It names the truth, the grid, the budget, the
# SBC design point and its prior, the prior-check layout, the reference,
# the criteria, the seed and the owner, and it lists the stages with the
# status each has before anything runs. It can be printed, written next
# to a card and diffed against an earlier version; run_validation()
# executes it.

#' Plan the validation of a bmm model
#'
#' `r lifecycle::badge("experimental")`
#'
#' Builds a `bmmtools_validation_plan`: everything [run_validation()]
#' needs to validate one model, resolved before anything is fitted. Every
#' argument left `NULL` is filled from the model's [validation_defaults()]
#' entry, or for a model without one from the generic grid, in which case
#' `pars` is required.
#'
#' @param model A `bmmodel`, or the name of a model with a
#'   [validation_defaults()] entry, which is then built with the entry's
#'   variable names (bmm is needed for that).
#' @param pars Named population values on the link scale, as in
#'   [simulate_recovery()].
#' @param sds Named between-subject SDs on the link scale; `NULL` takes the
#'   entry's.
#' @param cors A correlation matrix between subject values, as in
#'   [simulate_recovery()]; `NULL` takes the entry's, which may be none.
#' @param grid A data frame with the columns `n_subjects` and `n_trials`,
#'   one row per design.
#' @param reps Replications per design.
#' @param sampler A named list passed to the fitter of every recovery cell
#'   (`chains`, `iter`, `warmup`, `cores`, `backend`, ...). A list given
#'   here changes the entries it names and keeps the others. It may not
#'   set `prior` or an abbreviation of it (`pri`), nor may `sbc$sampler`
#'   or `prior_check$sampler`: the calibration's prior is `sbc$prior`, and
#'   the recovery stage fits under bmm's default priors.
#' @param sbc A named list for the calibration: `n_subjects`, `n_trials`,
#'   `n_sims`, `prior` (a `brmsprior`, a data frame with the columns of
#'   `brms::set_prior()`, or `NULL` for bmm's defaults), `prior_reason`
#'   (why it is not bmm's default, printed on the card), `level`,
#'   `sampler`, `generator`, `cores_per_fit`, `thin_ranks` and `accept`
#'   (see [sbc()]), and `accept_reason` (why the rule is there, printed
#'   on the card with the rule and the number of data sets it refused).
#'   Named entries replace the entry's, the rest are kept,
#'   except that a `prior` other than the entry's, given without a
#'   `prior_reason`, drops the entry's reason. The prior is compared as
#'   given, column order and types included: a `brmsprior` with the same
#'   rows as an entry's data frame, the entry's columns in another order,
#'   or a factor column counts as another prior. A `prior_reason` without
#'   a `prior`, or an `accept_reason` without an `accept`, is an error.
#' @param prior_check A named list for the prior predictive check:
#'   `n_subjects`, `n_trials`, `n_draws`, `range`, `range_reason` (why the
#'   range is what it is, printed on the card), `summary` and `sampler`
#'   (see [prior_check()]). Merged as `sbc` is: a `range` other than the
#'   entry's, given without a `range_reason`, drops the entry's reason,
#'   and a `range_reason` without a `range` is an error. The range is
#'   compared as given, names included, so `c(lo = 0.15, hi = 5)` counts
#'   as another range than the entry's `c(0.15, 5)`.
#' @param reference `NULL`, or a reference implementation's estimates for
#'   the agreement stage: a data frame with `term` and `estimate` (and
#'   optionally `ci_low`, `ci_high`) on the natural scale, as
#'   [cross_check()] takes it, plus the provenance columns `package`,
#'   `version`, `call`, `data_hash`, `date` and `source`.
#' @param convergence `NULL` for [check_convergence()]'s defaults, or a
#'   named list of its arguments, as in [recovery_grid()].
#' @param criteria A named list replacing some of the default criteria
#'   (see "Criteria").
#' @param gating `NULL`, or a named logical vector (or a named list of
#'   single logicals) saying by stage whether its verdicts gate the
#'   headline: `TRUE` gates, `FALSE` reports the verdict without gating
#'   on it. Stages left out keep the default, under which a stage gates
#'   when it is required (see "Stages"), except the prior predictive
#'   check, identifiability and the data requirements, which are reported.
#'   For example `c(identifiability = TRUE, data_requirements = TRUE)`
#'   lets the identifiability bars and the read-off withhold "validated"
#'   again. A required stage that does not gate must still run for
#'   the card to be complete. A stage set to `TRUE` that is not required,
#'   such as agreement, gates only when it runs; agreement's verdict is
#'   never judged, so gating on it withholds "validated" ("not judged").
#'   The plan stores only the entries that differ from the default (none:
#'   `NULL`), so a plan that never set it keeps its hash. No stage's key
#'   reads it: changing it reruns nothing, and changes the plan's hash.
#' @param reference_trials `NULL`, or the number of trials, one of the
#'   grid's, from which the recovery stage judges bias and the computation
#'   stage judges its fits: every design with at least that many trials,
#'   at every number of subjects. `NULL` takes the grid's second smallest
#'   number of trials, or its only one. The plan stores it only when it
#'   differs from that, and no stage's key reads it, so changing it reruns
#'   nothing.
#' @param reference_trials_reason Why the reference design is not the
#'   default, printed on the card; an error without `reference_trials` or
#'   with `reference_trials` at the default.
#' @param stages `NULL` for every stage that exists, or the names of the
#'   stages to run (see "Stages"). The run record always runs; a stage
#'   that reads the recovery grid needs `"recovery"` too.
#' @param formula,trial_design,generator As in [recovery_grid()]. `NULL`
#'   `formula` means [recovery_formula()] with correlated subject effects
#'   when there are at least two subject-varying parameters, so the
#'   individual-differences stage has correlations to score. A circular
#'   model the built-in adapters do not simulate (a `slot` or
#'   `slot_averaging` version of `mixture2p` or `mixture3p`, or
#'   `variable_precision = TRUE`) needs a `generator`; without one the
#'   plan is refused.
#' @param seed The master seed, required. Each stage derives its own from
#'   it (see "Seeds").
#' @param owner,version The entry's owner and plan version; `NULL` takes
#'   the entry's.
#'
#' @return A `bmmtools_validation_plan`: a named list with every field
#'   above resolved, plus `model_name`, `defaults` (`"bmmtools <version>
#'   entry"` or `"none"`), `re_cor`, `correlations`, `seeds`, `stages` (a
#'   tibble: `stage`, `order`, `title`, `required`, `status`, `issue`,
#'   `reason`), `hash` and `bmmtools_version`. `gating`,
#'   `reference_trials` and `reference_trials_reason` are present only when
#'   they differ from their defaults.
#'
#' @section Stages:
#' In card order: `run_record`, `prior_predictive`, `sbc`, `recovery`,
#' `computation`, `identifiability`, `individual_differences`,
#' `data_requirements`, `agreement`, `model_recovery` and
#' `posterior_checks`. A stage is `"planned"`; `"not built"` with the
#' issue that will build it (model recovery, #6);
#' `"not applicable"` with the reason (individual differences with fewer
#' than two subject-varying parameters; data requirements without a
#' subject-varying parameter, or without two numbers of trials at
#' `read_off_n_subjects` subjects in the grid; agreement without a
#' reference); or `"excluded"` when
#' `stages` leaves it out. All but agreement, model recovery and posterior
#' checks are required for a card to be called complete.
#'
#' @section Criteria:
#' `prior_bound_rate_max` (0.10): the largest floor or ceiling rate of the
#' prior predictive draws under the calibration's prior; under bmm's
#' defaults the rates are reported, not judged, unless the calibration
#' uses them. `sbc_ecdf_prob` (0.95): the simultaneous band of SBC's
#' ECDF-difference check no ranked variable may leave.
#' `sbc_flagged_fits_max` (0.05): the share of SBC fits, between 0 and 1,
#' that may fail a convergence check (an Rhat above 1.05, a rank ESS
#' ratio below 0.5, or a missing diagnostic); a fit that fails two checks
#' counts once, and the stage passes when at most
#' `floor(sbc_flagged_fits_max * n_fits)` fits fail, 5 of 100 by default.
#' 0 asks for no failed check in any fit, and the verdict then counts
#' failed checks.
#' `sbc_diagnostics_source` (`"sbc"`): where the Rhat and the tail ESS of
#' those checks come from. `"sbc"` reads SBC's statistics of each fit,
#' which join the fit's chains into one sequence, so chains that settle in
#' different places can pass them. `"chains"` reads the same statistics
#' computed over each fit's chains (the `chains` element of [sbc()]'s
#' record), which catches such fits and is also stricter on fits that mix
#' slowly: give the calibration's fits enough draws for a reliable Rhat
#' before choosing it. The bars are the same. A calibration
#' stored by a version of bmmtools that did not record the per-chain values
#' is not judged under `"chains"` until its stage reruns.
#' `convergence_rate_min` (0.95): the share of the recovery fits at the
#' reference design and above (see `reference_trials`) whose largest Rhat
#' is at most `rhat_max` and whose divergent transitions are at most
#' `divergent_max`, the bars of `convergence` (1.05 and 10 by default). A
#' cell without a fit fails; a fit that fails on its effective sample
#' size alone passes, and the computation stage reports how many do.
#' `coverage_level` (0.95) and `coverage_alpha`
#' (0.05): the coverage of every population parameter, its intervals
#' pooled over the designs, must not fall below `coverage_level` by a
#' one-sided binomial test at `coverage_alpha` divided by the number of
#' parameters; the between-subject SDs and the generating correlations are
#' held to the same test.
#' `bias_z_max` (0.5): the mean z-score of every population parameter,
#' over its fits at the reference design and above, within this bound
#' of 0.
#' `subject_coverage_min` (0.90): for every subject-varying parameter, the
#' share of a fit's subject intervals that cover the generating value,
#' averaged over all fits, at least this.
#' `reps_min` (10): the fewest replications of any design for the recovery
#' stage to be judged; with fewer, its replications row is not judged, and
#' the headline says "not judged".
#' `contraction_min` (0) and `z_mean_max` (2): the identifiability bars at
#' the largest design.
#' `read_off_r_low` (0.80) and `read_off_n_subjects` (50): the data
#' requirements read-off, the smallest `n_trials` at which every
#' subject-varying parameter's person-level `r_low` reaches the bar at
#' that many subjects; 0.80 is a convention, and the read-off at 0.70 and
#' 0.90 is reported beside it. They are the only criteria a stage reads:
#' changing any other reruns nothing.
#' `sbc_flagged_fits_max`, `sbc_diagnostics_source`, `bias_z_max`,
#' `subject_coverage_min` and `reps_min` are stored in the plan only when
#' they differ from their defaults, so a plan that never set them keeps
#' its hash.
#' `tolerance`: by metric, how far a number without a Monte Carlo
#' standard error may move between two runs before
#' [compare_validations()] flags it.
#'
#' @section Seeds:
#' The recovery grid runs under `seed`, the prior check under `seed + 1`,
#' the calibration under `seed + 2` and the draws of the posterior checks
#' under `seed + 3`. The seeds, the owner and the
#' reasons (`sbc$prior_reason`, `sbc$accept_reason`,
#' `prior_check$range_reason`, `reference_trials_reason`) are left out
#' of the plan's hash and of the stages' keys, so the hash changes only
#' when what is planned changes, and rewording a reason reruns nothing.
#'
#' @seealso [run_validation()], [validation_defaults()].
#'
#' @examplesIf requireNamespace("bmm", quietly = TRUE)
#' plan <- validation_plan(bmm::mixture2p(resp_error = "y"), seed = 1)
#' plan
#' \dontrun{
#' plan <- validation_plan("ezdm", seed = 20261024)
#' }
#'
#' @export
validation_plan <- function(model,
                            pars = NULL,
                            sds = NULL,
                            cors = NULL,
                            grid = NULL,
                            reps = NULL,
                            sampler = NULL,
                            sbc = NULL,
                            prior_check = NULL,
                            reference = NULL,
                            convergence = NULL,
                            criteria = NULL,
                            gating = NULL,
                            reference_trials = NULL,
                            reference_trials_reason = NULL,
                            stages = NULL,
                            formula = NULL,
                            trial_design = NULL,
                            generator = NULL,
                            seed,
                            owner = NULL,
                            version = NULL) {
  if (missing(seed)) {
    cli::cli_abort(c(
      "{.arg seed} is required.",
      i = "A plan is a record of what was run; every stage derives its \\
           seed from this one."
    ))
  }
  seed <- check_plan_seed(seed)
  name <- validation_model_name(model)
  entry <- validation_defaults(name)
  model <- resolve_plan_model(model, name, entry)
  # a circular version the adapters refuse fails every generating stage,
  # so it is refused here rather than one stage at a time in the run; a bmm
  # whose `simulate_data()` simulates it is the generator then
  refused <- !is.null(circular_refusal(model)) &&
    is.null(default_generator(model))
  if (is.null(generator) && refused) {
    abort_no_generator(model)
  }
  defaults <- if (is.null(entry)) {
    "none"
  } else {
    paste("bmmtools", package_version_string("bmmtools"), "entry")
  }
  base <- entry %||% generic_validation_defaults()

  if (is.null(pars)) {
    if (is.null(entry)) {
      cli::cli_abort(c(
        "{.arg pars} is required: {.val {name}} has no validation defaults.",
        i = "{.fn validation_defaults} lists the models that have them."
      ))
    }
    pars <- entry$pars
  }
  pars <- check_plan_numbers(pars, "pars")
  sds <- if (is.null(sds)) base$sds else check_plan_numbers(sds, "sds")
  cors <- cors %||% base$cors
  grid <- check_plan_grid(grid %||% base$grid)
  reps <- check_count(reps %||% base$reps, "reps")
  sampler <- merge_plan_list(base$sampler, sampler, "sampler")
  given_sbc <- names(sbc)
  sbc <- merge_plan_list(base$sbc, sbc, "sbc")
  given_pc <- names(prior_check)
  prior_check <- merge_plan_list(base$prior_check, prior_check, "prior_check")
  # the card prints the reasons, so a prior or range other than the
  # entry's, given without a reason, does not inherit the entry's, which
  # explains a prior that did not run or a range that is not judged; the
  # entry's own given again keeps it
  sbc <- drop_inherited_reason(sbc, base$sbc, given_sbc, "prior")
  prior_check <- drop_inherited_reason(
    prior_check, base$prior_check, given_pc, "range"
  )
  sbc["prior_reason"] <- list(
    check_plan_reason(sbc[["prior_reason"]], "sbc$prior_reason")
  )
  prior_check["range_reason"] <- list(check_plan_reason(
    prior_check[["range_reason"]], "prior_check$range_reason"
  ))
  if (is.null(sbc[["prior"]]) && !is.null(sbc[["prior_reason"]])) {
    cli::cli_abort(c(
      "{.arg sbc} gives a {.field prior_reason} but no {.field prior}.",
      i = "The reason says why the calibration's prior is not bmm's \\
           default, and the card prints it; without a prior the \\
           calibration runs under bmm's defaults. Give the prior, or \\
           leave out the reason."
    ))
  }
  # only when given: a NULL entry in every plan would change every
  # plan's hash and rerun every calibration that never asked for a rule,
  # so one given as NULL is dropped too
  for (field in c("accept", "accept_reason")) {
    if (field %in% names(sbc) && is.null(sbc[[field]])) sbc[field] <- NULL
  }
  check_sbc_accept(sbc[["accept"]], call = rlang::current_env())
  if (!is.null(sbc[["accept_reason"]])) {
    sbc["accept_reason"] <- list(
      check_plan_reason(sbc[["accept_reason"]], "sbc$accept_reason")
    )
    if (is.null(sbc[["accept"]])) {
      cli::cli_abort(c(
        "{.arg sbc} gives an {.field accept_reason} but no {.field accept}.",
        i = "The reason says why the calibration refuses some data sets, \
             and the card prints it beside the rule. Give the rule, or \
             leave out the reason."
      ))
    }
  }
  no_range <- is.null(prior_check[["range"]])
  if (no_range && !is.null(prior_check[["range_reason"]])) {
    cli::cli_abort(c(
      "{.arg prior_check} gives a {.field range_reason} but no \\
       {.field range}.",
      i = "The reason says why the range is what it is, and the card \\
           prints it under the prior check. Give the range, or leave out \\
           the reason."
    ))
  }
  sbc$sampler <- merge_plan_list(
    base$sbc$sampler, sbc$sampler, "sbc$sampler"
  )
  check_plan_sampler_prior(sampler, "sampler")
  check_plan_sampler_prior(sbc$sampler, "sbc$sampler")
  check_plan_sampler_prior(prior_check$sampler, "prior_check$sampler")
  check_plan_design(sbc, "sbc")
  check_plan_design(prior_check, "prior_check")
  sbc$n_sims <- check_count(sbc$n_sims, "sbc$n_sims")
  prior_check$n_draws <- check_count(prior_check$n_draws, "prior_check$n_draws")
  check_plan_prior(sbc[["prior"]])
  reference <- check_plan_reference(reference %||% base$reference)
  convergence <- check_convergence_arg(convergence)
  criteria <- merge_plan_criteria(criteria)
  gating <- check_plan_gating(gating)
  reference_trials_reason <- check_plan_reason(
    reference_trials_reason, "reference_trials_reason"
  )
  if (is.null(reference_trials) && !is.null(reference_trials_reason)) {
    cli::cli_abort(c(
      "{.arg reference_trials_reason} is given but {.arg reference_trials} \\
       is not.",
      i = "The reason says why the reference design is not the grid's \\
           second number of trials, and the card prints it. Give the \\
           number of trials, or leave out the reason."
    ))
  }
  if (!is.null(reference_trials)) {
    reference_trials <- resolve_reference_trials(
      list(grid = grid, reference_trials = reference_trials)
    )
    # the default given again is the plan without it
    if (reference_trials == resolve_reference_trials(list(grid = grid))) {
      if (!is.null(reference_trials_reason)) {
        cli::cli_abort(c(
          "{.arg reference_trials_reason} is given but \\
           {.arg reference_trials} is {reference_trials}, the default.",
          i = "The reason says why the reference design is not the \\
               default. Give another number of trials, or leave out the \\
               reason."
        ))
      }
      reference_trials <- NULL
    }
  }
  owner <- check_plan_string(owner %||% base$owner, "owner")
  version <- check_plan_string(version %||% base$version, "version")

  varying <- varying_parameters(sds)
  individual <- length(varying) >= 2L
  requirements <- data_requirements_reason(varying, grid, criteria)
  re_cor <- if (individual) "all" else "none"
  correlations <- if (individual) "model" else NULL

  plan <- list(
    model = model,
    model_name = name,
    defaults = defaults,
    pars = pars,
    sds = sds,
    cors = cors,
    grid = grid,
    reps = reps,
    sampler = sampler,
    sbc = sbc,
    prior_check = prior_check,
    reference = reference,
    convergence = convergence,
    criteria = criteria,
    formula = formula,
    trial_design = trial_design,
    generator = generator,
    re_cor = re_cor,
    correlations = correlations,
    sections = base$sections %||% list(),
    seed = seed,
    seeds = c(
      recovery = seed, prior_predictive = seed + 1, sbc = seed + 2,
      posterior_checks = seed + 3
    ),
    owner = owner,
    version = version,
    stages = plan_stages(stages, individual, reference, requirements),
    bmmtools_version = package_version_string("bmmtools")
  )
  # only when it differs from the default: a NULL entry would change the
  # hash of every plan that never set it (#63)
  plan$gating <- gating
  plan$reference_trials <- reference_trials
  plan$reference_trials_reason <- reference_trials_reason
  plan$hash <- plan_hash(plan)
  structure(plan, class = "bmmtools_validation_plan")
}

#' The bmm call that builds a model of this name, for a hint
#'
#' `bmm::<name>(...)` when bmm exports `name`; for a version class such as
#' `ezdm_4par`, the constructor with its `version` argument, read from the
#' constructor's own choices; `NULL` when bmm is not installed or neither
#' applies.
#' @noRd
plan_constructor_call <- function(name) {
  if (!requireNamespace("bmm", quietly = TRUE)) {
    return(NULL)
  }
  exported <- function(x) {
    fn <- tryCatch(getExportedValue("bmm", x), error = function(e) NULL)
    if (is.function(fn)) fn else NULL
  }
  if (!is.null(exported(name))) {
    return(paste0("bmm::", name, "(...)"))
  }
  # a version may hold an underscore (`slot_averaging`), so the name is
  # split at each underscore in turn
  splits <- gregexpr("_", name, fixed = TRUE)[[1L]]
  for (at in splits[splits > 0L]) {
    model <- substr(name, 1L, at - 1L)
    version <- substr(name, at + 1L, nchar(name))
    constructor <- exported(model)
    if (is.null(constructor) || !"version" %in% names(formals(constructor))) {
      next
    }
    versions <- tryCatch(
      eval(formals(constructor)$version, environment(constructor)),
      error = function(e) NULL
    )
    if (is.character(versions) && version %in% versions) {
      return(paste0("bmm::", model, "(..., version = \"", version, "\")"))
    }
  }
  NULL
}

#' Build a named model from its entry
#' @noRd
resolve_plan_model <- function(model, name, entry,
                               call = rlang::caller_env()) {
  if (inherits(model, "bmmodel")) {
    return(model)
  }
  if (is.null(entry)) {
    constructor_call <- plan_constructor_call(name)
    hint <- if (is.null(constructor_call)) {
      "Pass the model object with {.arg pars}."
    } else {
      "Pass the model object, such as {.code {constructor_call}}, with \\
       {.arg pars}."
    }
    cli::cli_abort(
      c(
        "{.val {name}} has no validation defaults, so it cannot be built \\
         from its name.",
        i = hint
      ),
      call = call
    )
  }
  rlang::check_installed("bmm", "to build a model from its name.")
  constructor <- tryCatch(
    getExportedValue("bmm", name),
    error = function(e) NULL
  )
  if (!is.function(constructor)) {
    cli::cli_abort(
      "bmm {package_version_string('bmm')} has no model {.val {name}}.",
      call = call
    )
  }
  # a call to bmm::<name>(), not exec() on the function: bmm's check for
  # missing arguments reads the function's name off sys.call(), which a
  # function object does not have (measured on bmm 1.4.1, `ezdm`)
  eval(rlang::call2(name, !!!entry$model_args, .ns = "bmm"))
}

#' @noRd
check_plan_seed <- function(seed, call = rlang::caller_env()) {
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed)) {
    cli::cli_abort(
      "{.arg seed} must be a single finite number, \\
       not {.obj_type_friendly {seed}}.",
      call = call
    )
  }
  as.double(seed)
}

#' @noRd
check_plan_numbers <- function(x, arg, call = rlang::caller_env()) {
  bad <- !is.numeric(x) || length(x) == 0L || !rlang::is_named(x) ||
    anyNA(x) || anyDuplicated(names(x)) > 0L
  if (bad) {
    cli::cli_abort(
      "{.arg {arg}} must be a named numeric vector without missing values \\
       or repeated names.",
      call = call
    )
  }
  x
}

#' @noRd
check_plan_grid <- function(grid, call = rlang::caller_env()) {
  needed <- c("n_subjects", "n_trials")
  bad <- !is.data.frame(grid) || !all(needed %in% names(grid)) ||
    nrow(grid) == 0L
  if (bad) {
    cli::cli_abort(
      c(
        "{.arg grid} must be a data frame with the columns \\
         {.field n_subjects} and {.field n_trials} and at least one row.",
        i = "One row per design, such as \\
             {.code expand.grid(n_subjects = c(20, 50), n_trials = 100)}."
      ),
      call = call
    )
  }
  for (column in needed) {
    values <- grid[[column]]
    bad <- !is.numeric(values) || anyNA(values) || any(values < 1) ||
      any(values != round(values))
    if (bad) {
      cli::cli_abort(
        "{.field {column}} in {.arg grid} must hold positive whole numbers.",
        call = call
      )
    }
  }
  data.frame(
    n_subjects = as.integer(grid$n_subjects),
    n_trials = as.integer(grid$n_trials)
  )
}

#' Replace the entries of a defaults list that a caller names
#'
#' `[<-` with `list()`, so that an explicit `NULL` (bmm's default prior,
#' say) replaces the entry rather than deleting it.
#'
#' @noRd
merge_plan_list <- function(base, given, arg, call = rlang::caller_env()) {
  if (is.null(given)) {
    return(base)
  }
  bad <- !is.list(given) || is.data.frame(given) ||
    (length(given) > 0L && !rlang::is_named(given))
  if (bad) {
    cli::cli_abort(
      "{.arg {arg}} must be a named list or {.code NULL}, \\
       not {.obj_type_friendly {given}}.",
      call = call
    )
  }
  out <- base %||% list()
  for (name in names(given)) out[name] <- list(given[[name]])
  out
}

#' Drop the entry's reason for a field the call changed without one
#'
#' `field` is `"prior"` or `"range"`, its reason `<field>_reason`; the
#' field counts as changed when it is given and differs from the entry's
#' as `plan_key()` stores it.
#' @noRd
drop_inherited_reason <- function(merged, base, given, field) {
  reason <- paste0(field, "_reason")
  changed <- field %in% given &&
    !identical(plan_key(merged[[field]]), plan_key(base[[field]]))
  if (changed && !reason %in% given) merged[reason] <- list(NULL)
  merged
}

#' A sampler list may not carry a prior
#'
#' In `sampler` it would reach every recovery fit, which the card says fit
#' under bmm's defaults; in the calibration's or the prior check's sampler
#' it collides with the prior the stage passes itself. An abbreviation
#' (`pri`) reaches `bmm::bmm()`'s `prior` by partial matching.
#' @noRd
check_plan_sampler_prior <- function(x, arg, call = rlang::caller_env()) {
  offending <- prior_abbreviations(names(x))
  if (length(offending) == 0L) {
    return(invisible(x))
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} may not set {.arg prior} or an abbreviation of it: \\
       {.val {offending}}.",
      x = validation_refused_dots()[["prior"]]
    ),
    call = call
  )
}

#' A reason printed on the card: `NULL`, or one string with something in it
#' @noRd
check_plan_reason <- function(x, arg, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(NULL)
  }
  string <- is.character(x) && length(x) == 1L && !is.na(x)
  if (!string || !nzchar(trimws(x))) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    what <- if (string) {
      "a blank string"
    } else {
      cli::format_inline("{.obj_type_friendly {x}}")
    }
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a single non-empty string or {.code NULL}, \\
         not {what}.",
        i = "The card prints it as a sentence; {.code NULL} prints none."
      ),
      call = call
    )
  }
  x
}

#' @noRd
check_plan_design <- function(x, arg, call = rlang::caller_env()) {
  for (field in c("n_subjects", "n_trials")) {
    check_count(x[[field]], paste0(arg, "$", field), call = call)
  }
  invisible(x)
}

#' @noRd
check_plan_prior <- function(prior, call = rlang::caller_env()) {
  if (is.null(prior) || inherits(prior, "brmsprior")) {
    return(invisible(prior))
  }
  if (!is.data.frame(prior) || !all(c("prior", "class") %in% names(prior))) {
    cli::cli_abort(
      c(
        "{.arg sbc$prior} must be a {.cls brmsprior}, a data frame with \\
         the columns of {.fn brms::set_prior}, or {.code NULL}.",
        i = "A data frame needs at least {.field prior} and \\
             {.field class}."
      ),
      call = call
    )
  }
  invisible(prior)
}

#' The provenance columns a reference table carries (D85)
#' @noRd
reference_provenance_columns <- function() {
  c("package", "version", "call", "data_hash", "date", "source")
}

#' @noRd
check_plan_reference <- function(reference, call = rlang::caller_env()) {
  if (is.null(reference)) {
    return(NULL)
  }
  needed <- c("term", "estimate", reference_provenance_columns())
  if (!is.data.frame(reference)) {
    cli::cli_abort(
      "{.arg reference} must be a data frame or {.code NULL}, \\
       not {.obj_type_friendly {reference}}.",
      call = call
    )
  }
  missing <- setdiff(needed, names(reference))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg reference} lacks the column{?s} {.val {missing}}.",
        i = "A reference names where its numbers come from: \\
             {.val {reference_provenance_columns()}}."
      ),
      call = call
    )
  }
  tibble::as_tibble(reference)
}

#' @noRd
merge_plan_criteria <- function(criteria, call = rlang::caller_env()) {
  out <- default_validation_criteria()
  if (is.null(criteria)) {
    return(out)
  }
  if (!is.list(criteria) || !rlang::is_named(criteria)) {
    cli::cli_abort(
      "{.arg criteria} must be a named list or {.code NULL}.",
      call = call
    )
  }
  unstored <- unstored_criteria_defaults()
  known <- c(names(out), names(unstored))
  unknown <- setdiff(names(criteria), known)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "{.arg criteria} has no criterion {.val {unknown}}.",
        i = "The criteria are {.val {known}}."
      ),
      call = call
    )
  }
  if ("tolerance" %in% names(criteria)) {
    tolerance <- criteria$tolerance
    if (!is.numeric(tolerance) || !rlang::is_named(tolerance)) {
      cli::cli_abort(
        "{.code criteria$tolerance} must be a named numeric vector.",
        call = call
      )
    }
    out$tolerance[names(tolerance)] <- tolerance
    criteria$tolerance <- NULL
  }
  if ("sbc_diagnostics_source" %in% names(criteria)) {
    source <- criteria$sbc_diagnostics_source
    if (!rlang::is_string(source) || !source %in% c("sbc", "chains")) {
      # nolint next: object_usage_linter. Used by cli's glue interpolation.
      found <- if (rlang::is_string(source)) {
        cli::format_inline("{.val {source}}")
      } else {
        cli::format_inline("{.obj_type_friendly {source}}")
      }
      cli::cli_abort(
        c(
          "{.code criteria$sbc_diagnostics_source} must be {.val sbc} or \\
           {.val chains}, not {found}.",
          i = "{.val sbc} reads SBC's statistics of each fit, {.val chains} \\
               reads the fit's chains."
        ),
        call = call
      )
    }
    out$sbc_diagnostics_source <- source
    criteria$sbc_diagnostics_source <- NULL
  }
  for (name in names(criteria)) {
    value <- criteria[[name]]
    if (!is.numeric(value) || length(value) != 1L || is.na(value)) {
      cli::cli_abort(
        "{.code criteria${name}} must be a single number.",
        call = call
      )
    }
    out[[name]] <- value
  }
  shares <- c(
    sbc_flagged_fits_max = paste(
      "the share of SBC fits that may fail a convergence check: 0.05",
      "allows 5 of 100"
    ),
    subject_coverage_min = paste(
      "the smallest mean share of a fit's subject intervals that cover the",
      "truth"
    )
  )
  for (name in intersect(names(shares), names(out))) {
    value <- out[[name]]
    if (value < 0 || value > 1) {
      cli::cli_abort(
        c(
          "{.code criteria${name}} must be a share between 0 and 1, \\
           not {value}.",
          i = "It is {shares[[name]]}."
        ),
        call = call
      )
    }
  }
  if (!is.null(out$bias_z_max) && out$bias_z_max < 0) {
    cli::cli_abort(
      "{.code criteria$bias_z_max} must be a bound of at least 0, not \\
       {out$bias_z_max}.",
      call = call
    )
  }
  reps_min <- out$reps_min
  if (!is.null(reps_min) && (reps_min < 1 || reps_min != round(reps_min))) {
    cli::cli_abort(
      "{.code criteria$reps_min} must be a whole number of at least 1, not \\
       {reps_min}.",
      call = call
    )
  }
  # stored only when it differs from the default, so that a plan that never
  # set it keeps its hash
  for (name in intersect(names(unstored), names(out))) {
    if (identical(out[[name]] == unstored[[name]], TRUE)) out[[name]] <- NULL
  }
  out
}

# Which stages gate the headline, as far as they differ from
# validation_gating_default(); `NULL` when nothing differs, so a plan that
# never set it keeps its hash. No stage's key reads it.
check_plan_gating <- function(gating, call = rlang::caller_env()) {
  if (is.null(gating)) {
    return(NULL)
  }
  if (is.list(gating) && all(lengths(gating) == 1L)) {
    gating <- unlist(gating)
  }
  if (!is.logical(gating) || !rlang::is_named(gating) || anyNA(gating)) {
    cli::cli_abort(
      c(
        "{.arg gating} must be a named logical vector, TRUE or FALSE by \
         stage, or {.code NULL}.",
        i = "For example {.code c(prior_predictive = TRUE)}."
      ),
      call = call
    )
  }
  default <- validation_gating_default()
  unknown <- setdiff(names(gating), names(default))
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "{.arg gating} names no stage {.val {unknown}}.",
        i = "The stages are {.val {names(default)}}."
      ),
      call = call
    )
  }
  twice <- unique(names(gating)[duplicated(names(gating))])
  if (length(twice) > 0L) {
    cli::cli_abort(
      "{.arg gating} names {.val {twice}} more than once.",
      call = call
    )
  }
  differs <- gating != default[names(gating)]
  if (!any(differs)) {
    return(NULL)
  }
  gating <- gating[differs]
  gating[order(match(names(gating), names(default)))]
}

# The parameters with a between-subject SD above 0: the ones the SD, subject
# and data-requirements verdicts are about
varying_parameters <- function(sds) {
  names(sds)[!is.na(sds) & sds > 0]
}

# The number of trials from which bias and computation are judged upward: the
# plan's, or the grid's second smallest number of trials (its only one when
# it has one). `[[` because `$` would match `reference_trials_reason`.
resolve_reference_trials <- function(plan, call = rlang::caller_env()) {
  levels <- sort(unique(as.integer(plan$grid$n_trials)))
  given <- plan[["reference_trials"]]
  if (is.null(given)) {
    return(levels[[min(2L, length(levels))]])
  }
  number <- is.numeric(given) && length(given) == 1L && is.finite(given)
  if (!number || !given %in% levels) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    found <- if (number) {
      format(given)
    } else {
      cli::format_inline("{.obj_type_friendly {given}}")
    }
    cli::cli_abort(
      c(
        "{.arg reference_trials} must be one of the grid's numbers of \\
         trials, not {found}.",
        i = "The grid has {.val {levels}}."
      ),
      call = call
    )
  }
  as.integer(given)
}

#' @noRd
check_plan_string <- function(x, arg, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(NA_character_)
  }
  if (!is.character(x) || length(x) != 1L) {
    cli::cli_abort(
      "{.arg {arg}} must be a single string, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  x
}

#' Why the data requirements stage cannot run on a plan, or `NA`
#'
#' D83 reads the smallest `n_trials` off the person-level correlation at
#' `criteria$read_off_n_subjects`: it needs a subject-varying parameter,
#' that many subjects in the grid, and two numbers of trials there.
#' @noRd
data_requirements_reason <- function(varying, grid, criteria) {
  n <- criteria$read_off_n_subjects
  trials <- unique(grid$n_trials[grid$n_subjects == n])
  if (length(varying) == 0L) {
    "no subject-varying parameter"
  } else if (length(trials) == 0L) {
    sprintf("the grid has no design with %s subjects", format(n))
  } else if (length(trials) == 1L) {
    sprintf("the grid has one number of trials at %s subjects", format(n))
  } else {
    NA_character_
  }
}

#' The stage table of a plan, before anything runs
#' @noRd
plan_stages <- function(stages, individual, reference,
                        requirements = NA_character_,
                        call = rlang::caller_env()) {
  table <- validation_stage_table()
  known <- table$stage
  if (!is.null(stages)) {
    if (!is.character(stages) || anyNA(stages)) {
      cli::cli_abort(
        "{.arg stages} must be a character vector of stage names.",
        call = call
      )
    }
    unknown <- setdiff(stages, known)
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "{.arg stages} names no stage {.val {unknown}}.",
          i = "The stages are {.val {known}}."
        ),
        call = call
      )
    }
    stages <- union("run_record", stages)
    readers <- table$stage[!is.na(table$reads) & table$built]
    orphans <- intersect(stages, readers)
    if (length(orphans) > 0L && !"recovery" %in% stages) {
      cli::cli_abort(
        c(
          "{.val {orphans}} read{?s/} the recovery grid, which {.arg stages} \\
           leaves out.",
          i = "Add {.val recovery} to {.arg stages}."
        ),
        call = call
      )
    }
  }

  status <- ifelse(table$built, "planned", "not built")
  reason <- ifelse(
    table$built, NA_character_, sprintf("not run (#%d)", table$issue)
  )
  if (!individual) {
    at <- table$stage == "individual_differences"
    status[at] <- "not applicable"
    reason[at] <- "fewer than two subject-varying parameters"
  }
  if (!is.na(requirements)) {
    at <- table$stage == "data_requirements"
    status[at] <- "not applicable"
    reason[at] <- requirements
  }
  if (is.null(reference)) {
    at <- table$stage == "agreement"
    status[at] <- "not applicable"
    reason[at] <- "no reference implementation"
  }
  if (!is.null(stages)) {
    at <- !table$stage %in% stages & status == "planned"
    status[at] <- "excluded"
    reason[at] <- "not in `stages`"
  }
  tibble::tibble(
    stage = table$stage,
    order = table$order,
    title = table$title,
    required = table$required,
    status = status,
    issue = table$issue,
    reason = reason
  )
}

#' What a plan's hash is computed over
#'
#' Formulas enter deparsed and functions as their text, as in the cache
#' key, so that an environment never changes the hash. The seeds, the
#' owner, the version string, the bmmtools version and the reasons are
#' left out (D84): the hash answers whether what is planned changed.
#'
#' @noRd
plan_hash_input <- function(plan) {
  excluded <- c(
    "seed", "seeds", "owner", "version", "bmmtools_version", "hash",
    "defaults"
  )
  fields <- unclass(plan)[setdiff(names(plan), excluded)]
  plan_key(without_plan_reasons(fields))
}

# `sbc$prior_reason`, `sbc$accept_reason`, `prior_check$range_reason` and
# `reference_trials_reason` are prose printed on the card; they say why, not
# what is run, so neither the plan's hash nor a stage's key reads them
without_plan_reasons <- function(fields) {
  fields["reference_trials_reason"] <- NULL
  if (is.list(fields$sbc)) {
    fields$sbc["prior_reason"] <- NULL
    fields$sbc["accept_reason"] <- NULL
  }
  if (is.list(fields$prior_check)) {
    fields$prior_check["range_reason"] <- NULL
  }
  fields
}

#' Reduce a plan field to what can be hashed reproducibly
#' @noRd
plan_key <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (inherits(x, "formula") || inherits(x, "bmmformula")) {
    return(formula_key(x))
  }
  if (is.function(x)) {
    return(function_key(x))
  }
  if (is.data.frame(x)) {
    return(lapply(as.list(x), plan_key))
  }
  if (is.list(x)) {
    out <- lapply(unclass(x), plan_key)
    names(out) <- names(x)
    return(out)
  }
  x
}

#' @noRd
plan_hash <- function(plan) {
  rlang::hash(plan_hash_input(plan))
}

#' Format and print a validation plan
#'
#' @param x A `bmmtools_validation_plan`.
#' @param ... Not used.
#' @return `format()` returns the lines; `print()` writes them and returns
#'   `x` invisibly.
#' @export
format.bmmtools_validation_plan <- function(x, ...) {
  numbers <- function(v) {
    if (is.null(v) || length(v) == 0L) {
      return("none")
    }
    paste(names(v), "=", signif(v, 3), collapse = ", ")
  }
  sampler <- function(s) {
    if (length(s) == 0L) {
      return("the fitter's defaults")
    }
    paste(names(s), "=", vapply(s, format_plan_value, ""), collapse = ", ")
  }
  stages <- x$stages
  stage_lines <- sprintf(
    "  %2d %-24s %-15s%s",
    stages$order, stages$stage, stages$status,
    ifelse(is.na(stages$reason), "", paste0(" ", stages$reason))
  )
  sbc_prior <- if (is.null(x$sbc[["prior"]])) {
    "bmm's default priors"
  } else {
    "the plan's own prior"
  }
  c(
    sprintf(
      "<bmmtools validation plan> %s, version %s, hash %s",
      x$model_name, format_plan_version(x$version), substr(x$hash, 1L, 8L)
    ),
    sprintf("Owner: %s; defaults: %s", na_or(x$owner, "none"), x$defaults),
    sprintf("Truth (link scale): %s", numbers(x$pars)),
    sprintf("Subject SDs (link scale): %s", numbers(x$sds)),
    sprintf(
      "Grid: %d design%s x %d replication%s (n_subjects %s; n_trials %s)",
      nrow(x$grid), if (nrow(x$grid) == 1L) "" else "s",
      x$reps, if (x$reps == 1L) "" else "s",
      paste(unique(x$grid$n_subjects), collapse = ", "),
      paste(unique(x$grid$n_trials), collapse = ", ")
    ),
    sprintf("Sampler: %s", sampler(x$sampler)),
    sprintf(
      "SBC: %d simulations at %d subjects x %d trials under %s",
      x$sbc$n_sims, x$sbc$n_subjects, x$sbc$n_trials, sbc_prior
    ),
    sprintf(
      "Prior check: %d draws at %d subjects x %d trials",
      x$prior_check$n_draws, x$prior_check$n_subjects,
      x$prior_check$n_trials
    ),
    sprintf(
      "Reference: %s",
      if (is.null(x$reference)) {
        "none"
      } else {
        paste(unique(x$reference$package), collapse = ", ")
      }
    ),
    sprintf("Seed: %s", format(x$seed)),
    "Stages:",
    stage_lines
  )
}

#' @rdname format.bmmtools_validation_plan
#' @export
print.bmmtools_validation_plan <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

#' @noRd
format_plan_value <- function(v) {
  if (is.null(v)) {
    return("NULL")
  }
  if (is.character(v)) {
    return(paste0("\"", paste(v, collapse = ", "), "\""))
  }
  paste(format(v), collapse = ", ")
}

#' @noRd
format_plan_version <- function(version) {
  if (is.na(version)) "unversioned" else version
}

#' @noRd
na_or <- function(x, y) {
  if (is.null(x) || (length(x) == 1L && is.na(x))) y else x
}

#' Write a validation plan to a file and read it back
#'
#' A plan is a list, so it round-trips through [saveRDS()]. Writing it
#' next to the card it produced keeps a record of what was planned that
#' can be compared with a later version by its `hash`.
#'
#' @param plan A `bmmtools_validation_plan`.
#' @param file A path ending in `.rds`.
#' @return `write_plan()` returns `file` invisibly; `read_plan()` the plan.
#' @examplesIf requireNamespace("bmm", quietly = TRUE)
#' plan <- validation_plan(bmm::mixture2p(resp_error = "y"), seed = 1)
#' file <- tempfile(fileext = ".rds")
#' write_plan(plan, file)
#' identical(read_plan(file)$hash, plan$hash)
#' @export
write_plan <- function(plan, file) {
  check_validation_plan(plan)
  check_plan_file(file)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  write_atomic(file, function(tmp) saveRDS(plan, tmp))
  invisible(file)
}

#' @rdname write_plan
#' @export
read_plan <- function(file) {
  check_plan_file(file)
  if (!file.exists(file)) {
    cli::cli_abort("{.file {file}} does not exist.")
  }
  plan <- readRDS(file)
  if (!inherits(plan, "bmmtools_validation_plan")) {
    cli::cli_abort(
      "{.file {file}} holds {.obj_type_friendly {plan}}, not a validation \\
       plan."
    )
  }
  plan
}

#' @noRd
check_plan_file <- function(file, call = rlang::caller_env()) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    cli::cli_abort(
      "{.arg file} must be a single path, not {.obj_type_friendly {file}}.",
      call = call
    )
  }
  invisible(file)
}

#' @noRd
check_validation_plan <- function(plan, arg = "plan",
                                  call = rlang::caller_env()) {
  if (!inherits(plan, "bmmtools_validation_plan")) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a validation plan, \\
         not {.obj_type_friendly {plan}}.",
        i = "{.fn validation_plan} makes one."
      ),
      call = call
    )
  }
  invisible(plan)
}
