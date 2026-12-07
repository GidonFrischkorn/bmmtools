#' Check whether a study design recovers the effects of interest
#'
#' `design_check()` answers a question asked before data are collected:
#' with this many subjects, this many trials and these plausible parameter
#' values, how often does a bmm model find the effect, and how well does it
#' recover each person's parameters? It converts the values to the model's
#' link scale, builds the [recovery_grid()] call for the design, runs it
#' into `dir` and returns the grid's result with a record of what was
#' asked.
#'
#' @param model A bmm model object, such as `bmm::mixture2p(resp_error =
#'   "y")`.
#' @param pars The population values on the natural scale, under the
#'   model's parameter names. Without conditions, a named numeric vector
#'   with one value per estimated parameter: `c(kappa = 8, thetat = 0.75)`.
#'   With conditions, a named list whose elements are either one number
#'   (the same value in every condition) or a named numeric vector with one
#'   value per condition: `list(kappa = c(A = 8, B = 5), thetat = 0.75)`.
#'   Every vector carries the same condition names in the same order; the
#'   first condition is the reference. Condition names consist of letters
#'   and digits. A fixed parameter of the model cannot be given.
#' @param n_subjects,n_trials Positive whole numbers, one or several
#'   without duplicates. Every number of subjects is crossed with every
#'   number of trials, and each pair is one design. `n_trials` is the
#'   number of trials per subject in each condition.
#' @param sds A named numeric vector with one entry per parameter in
#'   `pars`: the standard deviation of subjects around the population value
#'   on the link scale, in the reference condition. `0` means no individual
#'   differences in that parameter.
#' @param dir The directory the fits and their results are stored in,
#'   created if needed. A second call with the same arguments fits nothing,
#'   and a call with more `reps` fits only the new replications. Use a new
#'   directory for other values: [recovery_grid()] stops when the values
#'   differ from those stored.
#' @param reps The number of simulated data sets per design.
#' @param effect_sds Needed when `pars` has conditions, and `NULL`
#'   otherwise: a named numeric vector with, for every parameter whose `sds`
#'   entry is above 0, the standard deviation across subjects of the
#'   condition effect on the link scale, independent of the subject's
#'   level in the reference condition. With more than two conditions it
#'   applies to every non-reference condition. It must be above 0 for a
#'   parameter that varies between subjects; a parameter with an SD of 0
#'   takes none.
#' @param formula,prior The fit's formula and priors, passed to
#'   [recovery_grid()]. `NULL` uses the formula the grid writes for the
#'   design, with a condition effect and a subject-varying condition effect
#'   on every parameter, and bmm's default priors.
#' @param condition_col The name of the condition column in the simulated
#'   data and in the effect terms (`kappa_condition1`): letters and digits,
#'   starting with a letter.
#' @param trial_design,generator Passed to [recovery_grid()].
#' @param seed `NULL` or a single number, passed to [recovery_grid()]. The
#'   session's random number state is not changed.
#' @param workers `NULL`, a whole number of local R workers, or `"plan"`,
#'   passed to [recovery_grid()]; with workers, `seed` must be a single
#'   number.
#' @param ... Passed to the fitter, such as `chains`, `iter`, `cores` and
#'   `backend`, as in [recovery_grid()]. The arguments of [recovery_grid()]
#'   that `design_check()` sets itself cannot be given here.
#' @param .fitter For tests: a function used instead of `bmm::bmm()`.
#'
#' @return The [recovery_grid()] result, a `bmmtools_recovery` tibble with
#'   the added class `bmmtools_design_check` and an attribute
#'   `design_check`: a list with the values as given (`pars`, `sds`,
#'   `effect_sds`, `n_subjects`, `n_trials`, `reps`, `seed`), the
#'   conversion (`link_pars`, a data frame with `parameter`, `condition`,
#'   `link`, `natural` and `link_value`), the `conditions` and
#'   `condition_col` (`NULL` without conditions), the `model`'s classes and
#'   bmm version, the source of the priors (`"bmm default"` or `"user"`),
#'   the kind of fit (`"sampling"`), and `grid_args`, the arguments of the
#'   [recovery_grid()] call apart from `model` and `dir`.
#'   [summary()][summary.bmmtools_recovery()],
#'   [smallest_design()] and [plot_design()] work on the result as on any
#'   grid.
#'
#' @section Conditions:
#' A condition is a within-subject factor: every subject does every
#' condition. The effect of a condition is the difference of its link value
#' from the reference condition's, a treatment contrast, and is scored on
#' the link scale under the term `<parameter>_<condition_col><j>` for the
#' (j + 1)th condition. A parameter given one value has a true effect of 0
#' that is still estimated: for it, the share of intervals that exclude 0
#' is a false-positive rate.
#'
#' A subject's link value in the reference condition has the SD given in
#' `sds`; in every other condition it is the reference value plus an
#' effect with the SD given in `effect_sds`, drawn independently. The
#' default fit formula, `(1 + condition || id)`, assumes the same.
#'
#' For the weights of a `softmax` link (`thetat` and `thetant` of
#' `mixture3p`), the values are probabilities that sum to less than 1 in
#' every condition, and they are converted together: a change in one weight
#' changes the link value of every weight in the group.
#'
#' @section Run time:
#' Every replication of every design is a full Bayesian fit. Before
#' fitting, a message gives the number of fits and how many are already in
#' `dir`; after the first replication, another gives the time it took and
#' an estimate for the rest. Both have the class
#' `bmmtools_design_check_message` and can be silenced with
#' `suppressMessages(classes = "bmmtools_design_check_message")`.
#'
#' @seealso [recovery_grid()] for designs this function does not cover,
#'   [smallest_design()] to read off the smallest design that meets a
#'   target.
#'
#' @examples
#' \dontrun{
#' x <- design_check(
#'   bmm::mixture2p(resp_error = "y"),
#'   pars = list(kappa = c(A = 8, B = 5), thetat = 0.75),
#'   n_subjects = c(30, 60), n_trials = 100,
#'   sds = c(kappa = 0.3, thetat = 0.5),
#'   effect_sds = c(kappa = 0.15, thetat = 0.2),
#'   dir = "design-check", seed = 1
#' )
#' smallest_design(x,
#'   target = c(detected = 0.8), along = "n_subjects",
#'   by = NULL
#' )
#' }
#'
#' @export
design_check <- function(model,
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
                         .fitter = NULL) {
  rlang::check_installed("bmm", "for `design_check()`.")
  check_model(model)
  if (is.null(generator) && !can_generate(model)) {
    abort_no_generator(model)
  }
  values <- check_design_pars(pars, model)
  conditions <- values$conditions
  link_pars <- design_link_pars(values, model)
  n_subjects <- check_design_sizes(n_subjects, "n_subjects")
  n_trials <- check_design_sizes(n_trials, "n_trials")
  free <- unique(link_pars$parameter)
  sds <- check_design_sds(sds, free)
  effect_sds <- check_design_effect_sds(effect_sds, sds, conditions)
  reps <- check_count(reps, "reps")
  if (!rlang::is_string(dir) || !nzchar(dir)) {
    cli::cli_abort(
      "{.arg dir} must be a single path, not {.obj_type_friendly {dir}}."
    )
  }
  if (!is.null(conditions)) {
    rlang::try_fetch(
      check_tasks(conditions, condition_col, model),
      error = function(cnd) {
        cli::cli_abort(
          c(
            "{.arg condition_col} or the condition names of {.arg pars} \\
             can't be used.",
            i = "They become the {.arg tasks} and {.arg task_col} of \\
                 {.fn recovery_grid}."
          ),
          parent = cnd
        )
      }
    )
  }
  dots <- rlang::list2(...)
  check_design_dots(names(dots))
  workers <- check_workers_arg(workers)
  check_workers_needs(workers, list(seed))

  # a reference SD s0 and an effect SD s1 as cells: SD s0 in the
  # reference, sqrt(s0^2 + s1^2) elsewhere, correlation s0^2 over the
  # product of the cell SDs, so that the effect is independent of the
  # level, as `(1 + condition || id)` assumes
  if (is.null(conditions)) {
    grid_pars <- stats::setNames(link_pars$link_value, link_pars$parameter)
    grid_sds <- sds
    cors <- NULL
  } else {
    terms <- paste0(
      link_pars$parameter, "_", condition_col,
      link_pars$condition
    )
    grid_pars <- stats::setNames(link_pars$link_value, terms)
    reference <- link_pars$condition == conditions[[1L]]
    s0 <- sds[link_pars$parameter]
    s1 <- effect_sds[link_pars$parameter]
    s1[is.na(s1)] <- 0
    grid_sds <- stats::setNames(
      ifelse(reference, s0, sqrt(s0^2 + s1^2)), terms
    )
    cors <- diag(length(terms))
    dimnames(cors) <- list(terms, terms)
    for (a in seq_along(terms)) {
      for (b in seq_along(terms)) {
        same <- link_pars$parameter[[a]] == link_pars$parameter[[b]]
        if (a != b && same && grid_sds[[a]] > 0 && grid_sds[[b]] > 0) {
          cors[a, b] <- s0[[a]]^2 / (grid_sds[[a]] * grid_sds[[b]])
        }
      }
    }
  }
  grid_args <- c(
    list(
      grid = expand.grid(
        n_subjects = n_subjects, n_trials = n_trials,
        KEEP.OUT.ATTRS = FALSE
      ),
      pars = grid_pars,
      sds = grid_sds,
      cors = cors,
      tasks = conditions,
      task_col = condition_col,
      coding = if (is.null(conditions)) "cell" else "contrast",
      levels = c(
        "population", if (!is.null(conditions)) "effect", "sd", "subject"
      ),
      scale = "natural",
      subjects = "redraw",
      re_cor = "none",
      formula = formula,
      prior = prior,
      trial_design = trial_design,
      generator = generator,
      seed = seed,
      workers = workers
    ),
    dots
  )

  n_designs <- nrow(grid_args$grid)
  stored <- vapply(seq_len(reps), function(r) {
    vapply(seq_len(n_designs), function(i) {
      file.exists(cell_paths(dir, i, r)$est)
    }, logical(1))
  }, logical(n_designs))
  stored <- matrix(stored, nrow = n_designs)
  inform_design_cost(n_designs, reps, sum(stored), dots, workers)

  run_grid <- function(reps) {
    do.call(recovery_grid, c(
      list(model = model, dir = dir, reps = reps),
      grid_args,
      list(.fitter = .fitter)
    ))
  }
  out <- run_grid(1L)
  if (reps > 1L) {
    cells <- attr(out, "cells")
    first <- cells$fit_seconds[match(
      sprintf("row-%d", seq_len(n_designs)), cells$condition
    )]
    cli::cli_inform(
      design_projection(
        first, rowSums(!stored[, -1L, drop = FALSE]),
        workers_parallel(workers)
      ),
      class = "bmmtools_design_check_message"
    )
    out <- run_grid(reps)
  }

  attr(out, "design_check") <- list(
    version = 1L,
    model = list(class = class(model), bmm = package_version_string("bmm")),
    pars = pars,
    link_pars = link_pars,
    sds = sds,
    effect_sds = effect_sds,
    conditions = conditions,
    condition_col = if (!is.null(conditions)) condition_col,
    n_subjects = n_subjects,
    n_trials = n_trials,
    reps = reps,
    seed = seed,
    prior = if (is.null(prior)) "bmm default" else "user",
    fit = "sampling",
    grid_args = c(grid_args, list(reps = reps))
  )
  class(out) <- c("bmmtools_design_check", class(out))
  out
}

# `pars` as one named vector of natural values per condition. A list whose
# elements are all single numbers has no conditions. The names are checked
# against the model on the reference condition's values, by the check the
# engine uses.
check_design_pars <- function(pars, model, call = rlang::caller_env()) {
  named <- !is.null(names(pars)) && !anyNA(names(pars)) &&
    all(nzchar(names(pars))) && anyDuplicated(names(pars)) == 0L
  if (!(is.numeric(pars) || is.list(pars)) || !named) {
    cli::cli_abort(
      c(
        "{.arg pars} must be a named numeric vector or a named list of \\
         natural values, one name per parameter.",
        x = "Found {.obj_type_friendly {pars}} without a unique name for \\
             every element."
      ),
      call = call
    )
  }
  if (is.list(pars)) {
    shape <- vapply(pars, function(v) {
      if (!is.numeric(v) || length(v) == 0L) {
        "bad"
      } else if (length(v) == 1L && is.null(names(v))) {
        "single"
      } else if (length(v) >= 2L && !is.null(names(v)) &&
                   !anyNA(names(v)) && all(nzchar(names(v)))) {
        "conditions"
      } else {
        "bad"
      }
    }, character(1))
    if (any(shape == "bad")) {
      cli::cli_abort(
        c(
          "Each element of {.arg pars} must be one number or a numeric \\
           vector with one value per condition, named by condition.",
          x = "{.val {names(pars)[shape == \"bad\"]}} {?is/are} neither; \\
               a condition vector needs at least two named values."
        ),
        call = call
      )
    }
    per_condition <- pars[shape == "conditions"]
    conditions <- if (length(per_condition) > 0L) {
      names(per_condition[[1L]])
    }
    for (p in names(per_condition)) {
      if (!identical(names(per_condition[[p]]), conditions)) {
        cli::cli_abort(
          c(
            "Every condition vector in {.arg pars} must carry the same \\
             condition names in the same order.",
            x = "{.val {names(per_condition)[[1L]]}} has \\
                 {.val {conditions}}; {.val {p}} has \\
                 {.val {names(per_condition[[p]])}}."
          ),
          call = call
        )
      }
    }
  } else {
    conditions <- NULL
  }
  info <- model_parameters(model, names(pars))
  fixed <- intersect(names(pars), info$fixed)
  if (length(fixed) > 0L) {
    cli::cli_abort(
      "{.arg pars} names {.val {fixed}}, which the model fixes; give only \\
       estimated parameters.",
      call = call
    )
  }
  natural <- lapply(
    stats::setNames(nm = conditions %||% NA_character_),
    function(condition) {
      vapply(pars, function(v) {
        if (length(v) == 1L) as.double(v) else as.double(v[[condition]])
      }, double(1))
    }
  )
  check_pars(natural[[1L]], model, call = call)
  list(natural = natural, conditions = conditions)
}

# The table of natural and link values, one row per parameter and
# condition. A value outside its link's domain stops with the parameter and
# the condition named; a softmax group is converted jointly per condition.
design_link_pars <- function(values, model, call = rlang::caller_env()) {
  links <- model_parameters(model, names(values$natural[[1L]]))$links
  rows <- lapply(seq_along(values$natural), function(k) {
    natural <- values$natural[[k]]
    condition <- names(values$natural)[[k]]
    link <- link_of(names(natural), links)
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    where <- if (is.na(condition)) "" else paste0(" in condition ", condition)
    joint <- link %in% joint_links()
    link_value <- stats::setNames(double(length(natural)), names(natural))
    for (i in which(!joint)) {
      link_value[[i]] <- rlang::try_fetch(
        to_link(natural[[i]], link[[i]]),
        error = function(cnd) {
          cli::cli_abort(
            "{.arg pars}: the value of {.val {names(natural)[[i]]}}{where} \\
             can't be converted to its {.val {link[[i]]}} link.",
            parent = cnd, call = call
          )
        }
      )
    }
    if (any(joint)) {
      link_value[joint] <- rlang::try_fetch(
        to_link_values(natural[joint], links),
        error = function(cnd) {
          cli::cli_abort(
            "{.arg pars}: the {.val softmax} weights{where} can't be \\
             converted.",
            parent = cnd, call = call
          )
        }
      )
    }
    data.frame(
      parameter = names(natural),
      condition = condition,
      link = link,
      natural = unname(natural),
      link_value = unname(link_value)
    )
  })
  out <- do.call(rbind, rows)
  # parameter-major, conditions in their given order, as the grid's terms
  out <- out[order(match(out$parameter, names(values$natural[[1L]]))), ]
  rownames(out) <- NULL
  out
}

check_design_sizes <- function(x, arg, call = rlang::caller_env()) {
  ok <- is.numeric(x) && length(x) >= 1L && !anyNA(x) && all(is.finite(x)) &&
    all(x >= 1) && all(x == round(x))
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be one or more positive whole numbers, not \\
       {.obj_type_friendly {x}}.",
      call = call
    )
  }
  if (anyDuplicated(x) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} gives {.val {unique(x[duplicated(x)])}} more than once.",
      call = call
    )
  }
  as.integer(x)
}

check_design_sds <- function(sds, free, call = rlang::caller_env()) {
  if (!is.numeric(sds) || is.null(names(sds)) || anyNA(names(sds))) {
    cli::cli_abort(
      "{.arg sds} must be a named numeric vector of between-subject SDs on \\
       the link scale, one per parameter in {.arg pars}.",
      call = call
    )
  }
  unknown <- setdiff(names(sds), free)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "{.arg sds} names {.val {unknown}}, which {.arg pars} does not give.",
      call = call
    )
  }
  missing <- setdiff(free, names(sds))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg sds} is missing {.val {missing}}.",
        i = "Give an SD for every parameter in {.arg pars}; 0 means no \\
             individual differences."
      ),
      call = call
    )
  }
  bad <- names(sds)[!is.finite(sds) | sds < 0]
  if (length(bad) > 0L) {
    cli::cli_abort(
      "{.arg sds} must be finite and at least 0; {.val {bad}} {?is/are} not.",
      call = call
    )
  }
  sds[free]
}

check_design_effect_sds <- function(effect_sds, sds, conditions,
                                    call = rlang::caller_env()) {
  varying <- names(sds)[sds > 0]
  if (is.null(conditions)) {
    if (!is.null(effect_sds)) {
      cli::cli_abort(
        c(
          "{.arg effect_sds} is given, but {.arg pars} has no conditions.",
          i = "Leave it out, or give a parameter one value per condition."
        ),
        call = call
      )
    }
    return(NULL)
  }
  if (is.null(effect_sds)) {
    if (length(varying) == 0L) {
      return(NULL)
    }
    cli::cli_abort(
      c(
        "{.arg effect_sds} is needed because {.arg pars} has conditions.",
        i = "Give the SD across subjects of the condition effect, on the \\
             link scale, for {.val {varying}}."
      ),
      call = call
    )
  }
  if (!is.numeric(effect_sds) || is.null(names(effect_sds)) ||
        anyNA(names(effect_sds))) {
    cli::cli_abort(
      "{.arg effect_sds} must be a named numeric vector of SDs on the link \\
       scale.",
      call = call
    )
  }
  unknown <- setdiff(names(effect_sds), names(sds))
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "{.arg effect_sds} names {.val {unknown}}, which {.arg pars} does not \\
       give.",
      call = call
    )
  }
  missing <- setdiff(varying, names(effect_sds))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg effect_sds} is missing {.val {missing}}.",
        i = "Every parameter whose {.arg sds} entry is above 0 needs one."
      ),
      call = call
    )
  }
  given <- effect_sds[intersect(varying, names(effect_sds))]
  not_positive <- names(given)[!is.finite(given) | given <= 0]
  if (length(not_positive) > 0L) {
    cli::cli_abort(
      c(
        "{.arg effect_sds} must be above 0 for {.val {not_positive}}.",
        i = "An effect identical for all subjects cannot be simulated yet; \\
             give a small positive SD, such as 0.05."
      ),
      call = call
    )
  }
  constant <- setdiff(names(effect_sds), varying)
  constant <- constant[!effect_sds[constant] %in% 0]
  if (length(constant) > 0L) {
    cli::cli_abort(
      c(
        "{.arg effect_sds} is positive for {.val {constant}}, whose \\
         {.arg sds} entry is 0.",
        i = "A parameter that does not vary between subjects has no effect \\
             SD; leave it out."
      ),
      call = call
    )
  }
  effect_sds[intersect(names(sds), names(effect_sds))]
}

# The arguments of recovery_grid() that design_check() sets or leaves at
# their defaults; given in `...` they would collide with its own.
check_design_dots <- function(dot_names, call = rlang::caller_env()) {
  own <- setdiff(names(formals(design_check)), "...")
  reserved <- setdiff(names(formals(recovery_grid)), c(own, "..."))
  clash <- intersect(dot_names, reserved)
  if (length(clash) > 0L) {
    cli::cli_abort(
      c(
        "{.arg ...} names {.val {clash}}, which {.fn design_check} does not \\
         take.",
        i = "For a design it does not cover, call {.fn recovery_grid} \\
             directly; {.code attr(x, \"design_check\")$grid_args} holds \\
             the arguments of its call."
      ),
      call = call
    )
  }
  invisible(dot_names)
}

inform_design_cost <- function(n_designs, reps, n_stored, dots, workers) {
  chains <- dots$chains %||% 4
  iter <- dots$iter %||% getOption("brms.iter", 2000)
  total <- n_designs * reps
  # nolint start: object_usage_linter. Used by cli's glue interpolation.
  stored_text <- if (n_stored == 0L) {
    "none is stored in {.arg dir} yet"
  } else {
    paste0(
      n_stored, " of them ", if (n_stored == 1L) "is" else "are",
      " already stored in {.arg dir}"
    )
  }
  # nolint end
  cli::cli_inform(
    c(
      paste0(
        "{.fn design_check} runs ", total, " fit", if (total != 1L) "s",
        " (", n_designs, " design", if (n_designs != 1L) "s", " × ",
        reps, " replication", if (reps != 1L) "s", ") with full sampling, ",
        chains, " chain", if (chains != 1) "s", " of ", iter,
        " iterations; ", stored_text, "."
      )
    ),
    class = "bmmtools_design_check_message"
  )
}

# The sentence after the first replication: what it took and what the fits
# still to run will take. `first` holds each design's fit time in its first
# replication, `todo` how many of its replications are still to fit.
design_projection <- function(first, todo, parallel = FALSE) {
  measured <- sum(first)
  if (is.na(measured)) {
    return("No fit time was recorded, so no estimate can be given.")
  }
  remaining <- sum(first * todo)
  head <- paste0(
    "The first replication took ", format_duration(measured),
    " of fitting."
  )
  if (sum(todo) == 0L) {
    return(paste(head, "The other replications are already stored."))
  }
  paste0(
    head, " The ", sum(todo), " fit", if (sum(todo) != 1L) "s",
    " still to run ", if (sum(todo) == 1L) "needs" else "need",
    " about ", format_duration(remaining),
    if (parallel) {
      " of fit time, shared by the workers."
    } else {
      ", one fit at a time."
    }
  )
}

# A duration to two significant digits in the unit that keeps the number
# readable: seconds below 90 s, minutes below 90 minutes, hours otherwise.
format_duration <- function(seconds) {
  units <- c(second = 1, minute = 60, hour = 3600)
  unit <- if (seconds < 90) {
    "second"
  } else if (seconds < 90 * 60) {
    "minute"
  } else {
    "hour"
  }
  value <- signif(seconds / units[[unit]], 2)
  paste0(format(value, big.mark = ","), " ", unit, if (value != 1) "s")
}
