# Simulation-based calibration. SBC ranks only variables whose names match the
# fit's draw names (`b_kappa_Intercept`, not `kappa`) and skips the rest without
# an error, so `check_variable_names()` asserts the names built here.

# a `.` in a parameter name matches any character unquoted: `k.a` would also
# match `kXa`
escape_regex <- function(x) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
}

# What each ranked variable is a draw of: the level ("population", "sd", "cor",
# "subject") and the parameter, `NA` for a name no pattern of the model matches
sbc_variable_terms <- function(model, variables, group = "id") {
  patterns <- if (inherits(model, "bmmodel")) {
    sbc_variables(model, group, c("population", "sd", "cor", "subject"))
  }
  at <- vapply(variables, function(v) {
    which(vapply(patterns, grepl, logical(1), x = v))[1L]
  }, integer(1), USE.NAMES = FALSE)
  found <- names(patterns)[at]
  tibble::tibble(
    variable = variables,
    level = if (is.null(found)) NA_character_ else sub(":.*$", "", found),
    term = if (is.null(found)) NA_character_ else sub("^[^:]*:", "", found)
  )
}

# patterns over the free parameters only: a fixed parameter has a draw but no
# prior. A correlation gets both orders of the pair, brms may write either. The
# `_` after the parameter keeps `^b_kappa_` off `b_kappa2_Intercept`.
sbc_variables <- function(model, group, level, broad = FALSE,
                          named = NULL, call = rlang::caller_env()) {
  check_model(model, call = call)
  level <- rlang::arg_match(
    level, c("population", "sd", "cor", "subject"),
    multiple = TRUE, error_call = call
  )
  free <- model_parameters(model, named)$free
  esc <- escape_regex(free)
  out <- character(0)
  add <- function(out, patterns, lvl, terms) {
    c(out, stats::setNames(patterns, paste0(lvl, ":", terms)))
  }

  if ("population" %in% level) {
    out <- add(
      out,
      if (broad) paste0("^b_", esc, "_") else paste0("^b_", esc, "_Intercept$"),
      "population", free
    )
  }
  if (is.null(group)) {
    return(out)
  }
  g <- escape_regex(group)

  if ("sd" %in% level) {
    out <- add(
      out,
      if (broad) {
        paste0("^sd_", g, "__", esc, "_")
      } else {
        paste0("^sd_", g, "__", esc, "_Intercept$")
      },
      "sd", free
    )
  }
  if ("cor" %in% level && broad) {
    out <- add(out, paste0("^cor_", g, "__"), "cor", group)
  } else if ("cor" %in% level && length(free) > 1L) {
    pairs <- utils::combn(seq_along(free), 2L)
    a <- pairs[1L, ]
    b <- pairs[2L, ]
    terms <- vapply(
      seq_along(a),
      function(k) pair_term(free[[a[[k]]]], free[[b[[k]]]])$term,
      character(1)
    )
    forward <- paste0(
      "^cor_", g, "__", esc[a], "_Intercept__", esc[b], "_Intercept$"
    )
    backward <- paste0(
      "^cor_", g, "__", esc[b], "_Intercept__", esc[a], "_Intercept$"
    )
    out <- add(out, forward, "cor", terms)
    out <- add(out, backward, "cor", terms)
  }
  if ("subject" %in% level) {
    out <- add(
      out,
      if (broad) {
        paste0("^r_", g, "__", esc, "\\[")
      } else {
        paste0("^r_", g, "__", esc, "\\[.+,Intercept\\]$")
      },
      "subject", free
    )
  }
  out
}

sbc_variable_levels <- function(variables) {
  sub(":.*$", "", names(variables) %||% character(0))
}

# an error, never a warning: SBC matches `variables` to the draws by name and a
# mismatch gives a shorter `results$stats`, not a complaint; a warning in a run
# of a hundred fits is a line nobody reads
check_variable_names <- function(names, expected,
                                 call = rlang::caller_env()) {
  if (setequal(names, expected)) {
    return(invisible(names))
  }
  # nolint start: object_usage_linter. Used by cli's glue interpolation.
  only_generated <- setdiff(names, expected)
  only_expected <- setdiff(expected, names)
  # nolint end
  cli::cli_abort(
    c(
      "The generated truth names are not the names that would be ranked.",
      x = if (length(only_generated) > 0L) {
        "Generated but not ranked: {.val {only_generated}}."
      },
      x = if (length(only_expected) > 0L) {
        "Ranked but not generated: {.val {only_expected}}."
      },
      i = "Generated: {.val {names}}.",
      i = "Expected: {.val {expected}}.",
      i = "{.pkg SBC} matches these by name and says nothing when one \\
           does not match, so this is an error rather than an empty \\
           rank histogram. Please report it at \\
           {.url https://github.com/GidonFrischkorn/bmmtools/issues}."
    ),
    call = call
  )
}

# works on the parse tree: a regex reads `(1 | gr(id, cor = FALSE))` as the
# group `(id, cor = FALSE)`, and patterns built from it match nothing on the
# real fit. A group term is a parenthesis holding `|` or `||`.
sbc_formula_parts <- function(f, parameter, call = rlang::caller_env()) {
  terms <- flatten_sum(f[[3L]])
  is_group <- vapply(terms, is_group_term, logical(1))
  list(
    fixed = vapply(terms[!is_group], deparse1, character(1)),
    groups = lapply(
      terms[is_group], sbc_group_term,
      parameter = parameter, call = call
    )
  )
}

flatten_sum <- function(e) {
  if (is.call(e) && identical(e[[1L]], quote(`+`)) && length(e) == 3L) {
    return(c(flatten_sum(e[[2L]]), flatten_sum(e[[3L]])))
  }
  list(e)
}

is_group_term <- function(e) {
  if (!is.call(e) || !identical(e[[1L]], quote(`(`))) {
    return(FALSE)
  }
  inner <- e[[2L]]
  is.call(inner) && length(inner) == 3L &&
    as.character(inner[[1L]]) %in% c("|", "||")
}

# `1 | p | id` parses as `(1 | p) | id`, so a `|` left of a `|` is brms's
# correlation id. The group must be a bare name: `gr(id, cor = FALSE)`,
# `mm(id1, id2)` and `id:session` are refused.
sbc_group_term <- function(e, parameter, call = rlang::caller_env()) {
  inner <- e[[2L]]
  lhs <- inner[[2L]]
  group <- inner[[3L]]
  correlated <- identical(as.character(inner[[1L]]), "|") &&
    is.call(lhs) && identical(as.character(lhs[[1L]]), "|")
  effects <- if (correlated) lhs[[2L]] else lhs

  if (!is.symbol(group)) {
    cli::cli_abort(
      c(
        "The grouping factor of {.val {parameter}} is \\
         {.code {deparse1(group)}}, not a name.",
        i = "{.fn sbc} builds the {.field sd_}, {.field cor_} and \\
             {.field r_} draw names from the grouping factor, so it has \\
             to be a bare column name: {.code (1 | id)}, not \\
             {.code (1 | gr(id))} or {.code (1 | id:session)}."
      ),
      call = call
    )
  }
  list(
    effects = deparse1(effects),
    group = as.character(group),
    correlated = correlated
  )
}

# reads the group without checking the fixed part, as a user `generator` needs;
# `varying` holds the parameters whose own formula has the group term, so no
# `sd_` draw is asked for of one that does not vary
sbc_formula_groups <- function(formula, call = rlang::caller_env()) {
  if (!inherits(formula, "bmmformula")) {
    cli::cli_abort(
      "{.arg formula} must be a {.cls bmmformula}, \\
       not {.obj_type_friendly {formula}}.",
      call = call
    )
  }
  parameters <- names(formula) %||% seq_along(formula)
  found <- list()
  for (i in seq_along(formula)) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    parameter <- as.character(parameters[[i]])
    parts <- sbc_formula_parts(formula[[i]], parameter, call = call)
    if (length(parts$groups) == 0L) next
    if (length(parts$groups) > 1L) {
      # nolint next: object_usage_linter. Used by cli's glue interpolation.
      terms <- vapply(parts$groups, function(g) g$group, character(1))
      cli::cli_abort(
        c(
          "{.val {parameter}} varies over {length(parts$groups)} grouping \\
           factors: {.val {terms}}.",
          i = "{.fn sbc} simulates one set of subjects, so each parameter \\
               has at most one group term."
        ),
        call = call
      )
    }
    found[[parameter]] <- parts$groups[[1L]]
  }

  if (length(found) == 0L) {
    return(list(group = NULL, correlated = FALSE, varying = character(0)))
  }
  groups <- vapply(found, function(x) x$group, character(1))
  if (length(unique(groups)) > 1L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    labels <- paste0(names(groups), " (", groups, ")")
    cli::cli_abort(
      c(
        "The parameter formulas vary over more than one grouping \\
         factor: {.val {unique(groups)}}.",
        x = "Found: {.val {labels}}.",
        i = "{.fn sbc} simulates one set of subjects, so every parameter \\
             varies over the same one."
      ),
      call = call
    )
  }
  list(
    group = unname(groups[[1L]]),
    correlated = any(vapply(found, function(x) x$correlated, logical(1))),
    varying = names(found)
  )
}

# the default generator's map from a prior draw onto `pars`, `sds` and `cors` is
# exact for an intercept and at most one group term and guesswork for a
# covariate or task factor; the message points to `generator`
check_sbc_formula <- function(formula, call = rlang::caller_env()) {
  out <- sbc_formula_groups(formula, call = call)
  # nolint next: object_usage_linter. Used by cli's glue interpolation.
  parameters <- names(formula) %||% seq_along(formula)

  for (i in seq_along(formula)) {
    parts <- sbc_formula_parts(
      formula[[i]], as.character(parameters[[i]]),
      call = call
    )
    effects <- c(
      parts$fixed,
      vapply(parts$groups, function(g) g$effects, character(1))
    )
    offending <- effects[effects != "1"]
    if (length(offending) > 0L) {
      cli::cli_abort(
        c(
          "{.val {parameters[[i]]}} is not intercept-only: \\
           {.val {offending}}.",
          i = "The default generator maps a prior draw onto \\
               {.fn simulate_recovery}, which is exact for the formulas \\
               {.fn recovery_formula} writes and guesswork for a \\
               covariate or a task factor.",
          i = "Supply {.arg generator} to fit any formula: it takes the \\
               draw row whole, so bmmtools never has to interpret it."
        ),
        call = call
      )
    }
  }
  out
}

# a custom `m3`'s activation formulas define the model and reach its generator
# whole, so they are left out of the intercept-only check
sbc_parameter_formulas <- function(formula, model) {
  if (!adapter_reads_formula(model) || !inherits(formula, "bmmformula")) {
    return(formula)
  }
  formula[!names(formula) %in% model_resp_vars(model)$resp_cats]
}

# `ids` are the group labels in `data`'s order: the prior fit names its `r_`
# draws after them, `simulate_recovery()` numbers subjects 1..n.
# `balanced = FALSE` (user generator) records the modal row count.
sbc_layout <- function(data, group, balanced = TRUE,
                       call = rlang::caller_env()) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}.",
      call = call
    )
  }
  if (!group %in% names(data)) {
    cli::cli_abort(
      c(
        "{.arg data} has no column {.val {group}}.",
        i = "Available: {.val {names(data)}}."
      ),
      call = call
    )
  }
  counts <- table(as.character(data[[group]]))
  if (length(counts) == 0L) {
    cli::cli_abort(
      "{.arg data} has no rows, so there is no design to simulate over.",
      call = call
    )
  }

  trials <- as.integer(counts)
  modal <- trials[[which.max(tabulate(match(trials, unique(trials))))]]
  if (balanced && length(unique(trials)) > 1L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    odd <- paste0(
      names(counts)[trials != modal], " (", trials[trials != modal], ")"
    )
    cli::cli_abort(
      c(
        "{.arg data} is unbalanced: every subject must have the same \\
         number of rows.",
        x = "Most have {modal}; these do not: {.val {odd}}.",
        i = "{.fn simulate_recovery} generates a balanced design, so the \\
             layout it is given has to be one."
      ),
      call = call
    )
  }

  list(
    n_subjects = length(counts), n_trials = modal, group = group,
    ids = unique(as.character(data[[group]]))
  )
}

# `cores` collides inside `SBC_fit.SBC_backend_function()`, which sets it from
# `cores_arg`: `do.call()` fails with "formal argument matched by multiple
# actual arguments". The rest are set by `sbc()` or belong to `fit_cached()`.
sbc_refused_dots <- function() {
  c(
    cores = "use {.arg cores_per_fit}, which SBC gives to each fit",
    sample_prior = "{.fn sbc} sets it for the prior fit",
    file = "the file arguments belong to {.fn fit_cached}; the dataset \\
            fits are cached by SBC through {.arg cache_mode}",
    file_refit = "the file arguments belong to {.fn fit_cached}; use \\
                  {.arg refit}, which reaches the prior fit",
    file_compress = "the file arguments belong to {.fn fit_cached}; the \\
                     dataset fits do not go through it"
  )
}

check_sbc_dots <- function(dots, call = rlang::caller_env()) {
  if (length(dots) == 0L) {
    return(invisible(dots))
  }
  given <- names(dots) %||% rep("", length(dots))
  if (any(!nzchar(given))) {
    cli::cli_abort(
      c(
        "Every argument in {.arg ...} must be named.",
        i = "They are passed on to the fitter by name."
      ),
      call = call
    )
  }

  refused <- sbc_refused_dots()
  offending <- intersect(given, names(refused))
  if (length(offending) == 0L) {
    return(invisible(dots))
  }
  bullets <- stats::setNames(
    paste0("{.arg ", offending, "}: ", refused[offending]),
    rep("x", length(offending))
  )
  cli::cli_abort(
    c(
      "{.fn sbc} refuses {cli::qty(length(offending))}{?this/these} \\
       argument{?s} in {.arg ...}: {.val {offending}}.",
      bullets
    ),
    call = call
  )
}

# `posterior::subset_draws(regex = TRUE)` returns a zero-column object when a
# pattern matches nothing, per pattern, so coverage is checked per variable: a
# correlation has two patterns, only one can match, and both carry the same name
select_variables <- function(variables, available,
                             call = rlang::caller_env()) {
  matched <- lapply(variables, function(p) grep(p, available, value = TRUE))
  wanted <- names(variables) %||% variables
  found <- vapply(
    unique(wanted),
    function(w) sum(lengths(matched[wanted == w])),
    integer(1)
  )

  if (any(found == 0L)) {
    # nolint start: object_usage_linter. Used by cli's glue interpolation.
    missing <- names(found)[found == 0L]
    patterns <- unname(variables[wanted %in% missing])
    # nolint end
    cli::cli_abort(
      c(
        "No draw of the prior fit matches {cli::qty(length(missing))}\\
         {?this variable/these variables}: {.val {missing}}.",
        x = "Looked for: {.val {patterns}}.",
        i = "The fit has: {.val {available}}.",
        i = "{.pkg SBC} would rank what it found and say nothing about \\
             the rest, so this is an error rather than a shorter run."
      ),
      call = call
    )
  }
  unique(unlist(matched, use.names = FALSE))
}

# internal generic because bmm's mock backend returns a `bmmfit` whose `$fit` is
# a bare number, so nothing that reads draws runs on it; a test registers a
# `mockfit` method
prior_parameter_draws <- function(fit, n_sims, variables, seed = NULL, ...) {
  UseMethod("prior_parameter_draws")
}

#' @noRd
#' @export
prior_parameter_draws.default <- function(fit, n_sims, variables,
                                          seed = NULL, everything = FALSE,
                                          ...) {
  rlang::check_installed("brms", "to read prior draws from a fit.")
  subsample_prior_draws(
    posterior::as_draws_matrix(fit$fit),
    check_count(n_sims, "n_sims"), variables, seed,
    everything = everything
  )
}

# `posterior::subset_draws()` returns index order, so the pool is built by hand:
# the `n_sims` draws a run without `accept` uses, in its order
# (`sample.int(n, n)` begins with `sample.int(n, n_sims)`), then the rest.
subsample_prior_draws <- function(draws, n_sims, variables, seed = NULL,
                                  everything = FALSE,
                                  call = rlang::caller_env()) {
  selected <- posterior::subset_draws(
    draws,
    variable = select_variables(
      variables, posterior::variables(draws),
      call = call
    )
  )

  available <- posterior::ndraws(selected)
  if (available < n_sims) {
    cli::cli_abort(
      c(
        "The prior fit has {available} draw{?s}, fewer than the \\
         {n_sims} {.arg n_sims} asks for.",
        i = "Raise {.arg iter} or {.arg chains}, or lower {.arg n_sims}."
      ),
      call = call
    )
  }

  # the sample is across chains, so chains stop meaning anything; saying
  # so here is what keeps posterior from saying it on every call
  selected <- posterior::merge_chains(selected)
  rows <- with_seed_if(
    seed, sample.int(available, if (everything) available else n_sims)
  )
  if (!everything) {
    return(posterior::as_draws_matrix(
      posterior::subset_draws(selected, draw = rows)
    ))
  }
  first <- seq_len(n_sims)
  selected <- posterior::as_draws_matrix(selected)
  values <- matrix(
    as.numeric(selected),
    nrow = available, dimnames = list(NULL, posterior::variables(selected))
  )
  posterior::as_draws_matrix(
    values[c(sort(rows[first]), rows[-first]), , drop = FALSE]
  )
}

# `sbc_variables()` patterns over every free parameter are wrong when only some
# have a group term: they would ask a fit for `sd_id__thetat_Intercept` that it
# does not have, and a run the default generator can do is refused
sbc_varying_names <- function(varying) {
  pairs <- character(0)
  if (length(varying) > 1L) {
    combos <- utils::combn(varying, 2L)
    pairs <- vapply(
      seq_len(ncol(combos)),
      function(k) pair_term(combos[[1L, k]], combos[[2L, k]])$term,
      character(1)
    )
  }
  c(
    paste0("sd:", varying),
    paste0("cor:", pairs),
    paste0("subject:", varying)
  )
}

sbc_level_obstacle <- function(level, groups) {
  varying <- groups$varying
  if (level == "population" || length(varying) > 0L) {
    if (level != "cor") {
      return(NA_character_)
    }
    if (!groups$correlated) {
      return("its group terms are not correlated, so the fit has no \\
              {.field cor_} draws; write {.code (1 | p | id)} to \\
              correlate them")
    }
    if (length(varying) < 2L) {
      return("only {.val {varying}} varies between subjects, and a \\
              correlation needs two parameters that do")
    }
    return(NA_character_)
  }
  "no parameter of the formula has a group term, so the fit has no \\
   between-subject draws"
}

# `level` is what is ranked; what is drawn is all the formula implies, as ranks
# need the joint prior. The subject level is never drawn (`simulate_recovery()`
# draws it); its names come from the prior fit.
sbc_pattern_sets <- function(model, groups, group, level, named = NULL,
                             call = rlang::caller_env()) {
  dropped <- character(0)
  for (lvl in level) {
    obstacle <- sbc_level_obstacle(lvl, groups)
    if (is.na(obstacle)) next
    dropped <- c(dropped, lvl)
    cli::cli_inform(c(
      "Dropping the {.val {lvl}} level: {obstacle}.",
      i = "The other levels are ranked as asked."
    ))
  }
  rank <- setdiff(level, dropped)

  # what is drawn is decided by the same obstacles, over all three
  # drawable levels --- not by `dropped`, which only ever holds levels
  # the caller asked to rank. Reading it off `dropped` would leave `cor`
  # in the drawn set whenever `level` omitted it, and the default
  # `recovery_formula()` writes uncorrelated group terms, so the
  # commonest call of all would ask a real fit for a `cor_` draw it does
  # not have --- after the prior fit had already run.
  drawable <- c("population", "sd", "cor")
  draw <- drawable[
    is.na(vapply(drawable, sbc_level_obstacle, character(1), groups = groups))
  ]
  has_group <- length(groups$varying) > 0L
  patterns <- sbc_variables(
    model, if (has_group) group else NULL, union(draw, rank),
    named = named, call = call
  )
  levels <- sbc_variable_levels(patterns)
  patterns <- patterns[
    levels == "population" | names(patterns) %in%
      sbc_varying_names(groups$varying)
  ]
  levels <- sbc_variable_levels(patterns)

  list(
    draw = patterns[levels %in% draw],
    rank = patterns[levels %in% rank],
    take = patterns,
    level = rank
  )
}

# brms's `r_<g>__<par>[<label>,Intercept]` draws are deviations from the
# intercept, `truth$subjects` are absolute: unchanged they look like
# miscalibration. Matched on `id` and `term`, not position.
sbc_subject_truths <- function(truth, group, ids) {
  subjects <- truth$subjects
  if (nrow(subjects) == 0L) {
    # paste0() would recycle the empty term to one name, not to none
    return(stats::setNames(numeric(0), character(0)))
  }
  population <- stats::setNames(
    truth$population$true_value, truth$population$term
  )
  deviations <- subjects$true_value - unname(population[subjects$term])
  labels <- ids[as.integer(subjects$id)]
  stats::setNames(
    as.double(deviations),
    paste0("r_", group, "__", subjects$term, "[", labels, ",Intercept]")
  )
}

# `simulate_recovery()` calls the column `id` and numbers subjects 1..n; the
# data set fits must carry the formula's name and the labels of the user's
# `data`, which the prior fit's `r_` draws are named after
relabel_subjects <- function(data, group, ids) {
  names(data)[names(data) == "id"] <- group
  # the simulated column is a factor with levels 1..n in order, so its
  # integer codes are the subject numbers
  data[[group]] <- factor(ids[as.integer(data[[group]])], levels = ids)
  data
}

# brms does not guarantee which order of a pair it writes, so both are looked
# for and the one the fit has is kept; a pair with no draw is left out and its
# correlation stays 0
sbc_cor_names <- function(varying, group, available) {
  if (length(varying) < 2L) {
    return(list())
  }
  combos <- utils::combn(varying, 2L)
  out <- list()
  for (k in seq_len(ncol(combos))) {
    a <- combos[[1L, k]]
    b <- combos[[2L, k]]
    found <- intersect(
      c(
        paste0("cor_", group, "__", a, "_Intercept__", b, "_Intercept"),
        paste0("cor_", group, "__", b, "_Intercept__", a, "_Intercept")
      ),
      available
    )
    if (length(found) > 0L) {
      out[[length(out) + 1L]] <- list(a = a, b = b, name = found[[1L]])
    }
  }
  out
}

sbc_cor_matrix <- function(row, pairs, varying) {
  if (length(pairs) == 0L) {
    return(NULL)
  }
  out <- diag(length(varying))
  dimnames(out) <- list(varying, varying)
  for (pair in pairs) {
    out[pair$a, pair$b] <- row[[pair$name]]
    out[pair$b, pair$a] <- row[[pair$name]]
  }
  out
}

# a wide SD prior (brms's default half-`student_t(3, 0, 2.5)` is one) can draw a
# log-scale SD of `kappa` near 9.5, a concentration near exp(2 + 2 x 9.5), and
# `rmixture2p()` then fails with `node stack overflow`.
simulate_from_draw <- function(row, row_number, model, layout, population,
                               free, sds, varying, pairs,
                               call = rlang::caller_env()) {
  tryCatch(
    simulate_recovery(
      model,
      pars = stats::setNames(unname(row[population]), free),
      n_subjects = layout$n_subjects,
      n_trials = layout$n_trials,
      sds = if (length(sds) > 0L) {
        stats::setNames(unname(row[sds]), varying)
      },
      cors = sbc_cor_matrix(row, pairs, varying),
      formula = layout$formula,
      trial_design = layout$trial_design,
      seed = NULL
    ),
    error = function(e) {
      # rethrown naming the draw, not recovered from: the failure belongs to
      # the prior
      # nolint next: object_usage_linter. Used by cli's glue interpolation.
      shown <- paste0(names(row), " = ", format(row, digits = 4))
      cli::cli_abort(
        c(
          "Simulating data set {row_number} from its prior draw failed.",
          x = "The draw was: {.val {shown}}.",
          i = "These are values the {.emph prior} allows, on the link \
               scale, not values anyone would fit. A prior wide enough \
               to put mass where the model cannot generate is itself \
               the finding: tighten it and run {.fn sbc} again, or check \
               it first with {.fn prior_check}."
        ),
        parent = e, call = call
      )
    }
  )
}

# the columns the model's adapter reads, keyed by subject (`ids[i]` becomes
# `id = i`; other columns of `data` are ignored). A count model always gets one,
# so each simulated row holds the trials of its row of `data`.
sbc_trial_design <- function(data, model, layout,
                             call = rlang::caller_env()) {
  if (is.na(adapter_name(model))) {
    # bmm's `simulate_data()` reads the columns it needs and redraws any
    # response column it finds, so the design is `data` without its
    # grouping column and the model's response columns
    if ("id" %in% names(data) && !identical(layout$group, "id")) {
      cli::cli_abort(
        c(
          "{.arg data} has a column {.val id} besides its grouping column \\
           {.val {layout$group}}.",
          i = "Rename it: the default generator numbers the subjects in a \\
               column of that name."
        ),
        call = call
      )
    }
    columns <- setdiff(
      names(data), c(layout$group, model_response_columns(model))
    )
    if (length(columns) == 0L) {
      return(NULL)
    }
    out <- data.frame(
      id = match(
        as.character(data[[layout$group]]),
        layout$ids %||% as.character(seq_len(layout$n_subjects))
      ),
      as.data.frame(data)[columns],
      check.names = FALSE
    )
    rownames(out) <- NULL
    return(out)
  }
  columns <- design_columns_read(model)
  if (length(columns) == 0L) {
    return(NULL)
  }
  count <- length(count_design_columns(model)) > 0L
  if (!is.null(count_total_columns(model))) {
    data <- as.data.frame(data)
    data$n_trials <- sbc_row_totals(data, model, call = call)
  }
  missing <- setdiff(columns, names(data))
  if (length(missing) > 0L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    reads <- if (count) "per row" else "per trial"
    cli::cli_abort(
      c(
        "{cli::qty(missing)}{.arg data} lacks the column{?s} \\
         {.val {missing}}, which the generator for \\
         {.cls {adapter_name(model)}} reads {reads}.",
        i = "The default generator takes the design from {.arg data}."
      ),
      call = call
    )
  }
  ids <- layout$ids %||% as.character(seq_len(layout$n_subjects))
  out <- data.frame(
    id = match(as.character(data[[layout$group]]), ids),
    as.data.frame(data)[columns],
    check.names = FALSE
  )
  rownames(out) <- NULL
  out <- sbc_stimulus_numbers(out, model)
  check_count_design(out, model, in_data = TRUE, call = call)
  out
}

# bmm's data check reads an `sdt_yn` factor or character stimulus holding "0"
# and "1" as numbers (`.validate_sdt_stimulus()`); anything else is left for
# `check_count_design()` to refuse.
sbc_stimulus_numbers <- function(design, model) {
  columns <- count_design_columns(model)
  if (length(columns) != 2L) {
    return(design)
  }
  stimulus <- design[[columns[[1L]]]]
  if (is.factor(stimulus) || is.character(stimulus)) {
    text <- as.character(stimulus)
    if (all(text %in% c("0", "1"))) {
      design[[columns[[1L]]]] <- as.numeric(text)
    }
  }
  design
}

# the trials in a row of `m3` with numbers of options and of `sdt_ranking` are
# its total over the response columns (`count_total_columns()`); `NA` counts as
# 0, as bmm reads it
sbc_row_totals <- function(data, model, call = rlang::caller_env()) {
  cats <- count_total_columns(model)
  missing <- setdiff(cats, names(data))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{cli::qty(missing)}{.arg data} lacks the column{?s} \\
         {.val {missing}}.",
        i = "The default generator for {.cls {adapter_name(model)}} reads \\
             each row's number of trials as its total over {.val {cats}}."
      ),
      call = call
    )
  }
  numeric <- vapply(data[cats], is.numeric, logical(1))
  if (!all(numeric)) {
    cli::cli_abort(
      c(
        "{.arg data}'s column{?s} {.val {cats[!numeric]}} must be numeric.",
        i = "They are counts, and each row's total over them is its number \\
             of trials."
      ),
      call = call
    )
  }
  unname(rowSums(data[cats], na.rm = TRUE))
}

# SBC calls the generator without arguments, so the row counter lives in this
# closure; `future.chunk.size = Inf` pins the sequential branch, as futures
# workers would each copy the counter and emit the same rows twice.
sbc_generator <- function(draws, rank, model, layout, correlated, group,
                          named = NULL, call = rlang::caller_env()) {
  # a plain matrix, not `as.matrix()`: that keeps the `draws_matrix`
  # class, whose `[` drops the variable names one row at a time and
  # would then index every value as NA
  draws <- posterior::as_draws_matrix(draws)
  available <- posterior::variables(draws)
  values <- matrix(
    as.numeric(draws),
    nrow = posterior::ndraws(draws), dimnames = list(NULL, available)
  )
  free <- model_parameters(model, named)$free
  population <- paste0("b_", free, "_Intercept")

  sds <- stats::setNames(
    paste0("sd_", group, "__", free, "_Intercept"), free
  )
  sds <- sds[sds %in% available]
  varying <- names(sds)
  pairs <- if (correlated) {
    sbc_cor_names(varying, group, available)
  } else {
    list()
  }
  ids <- layout$ids %||% as.character(seq_len(layout$n_subjects))
  subject_names <- grep(
    paste0("^r_", escape_regex(group), "__"), rank,
    value = TRUE
  )

  # the row counter lives in its own environment rather than behind
  # `<<-`: SBC calls the generator with no arguments, so which row it is
  # on has to be kept somewhere, and an explicit environment says where
  state <- rlang::env(row = 0L) # nolint: object_usage_linter. Used in `f`.
  f <- function() {
    state$row <- state$row + 1L
    row_number <- state$row
    if (row_number > nrow(values)) {
      cli::cli_abort(
        c(
          "The generator has only {nrow(values)} prior draw{?s} and was \\
           asked for a {row_number}{.strong th} data set.",
          i = "{.fn sbc} draws exactly {.arg n_sims} rows, so \\
               {.fn SBC::generate_datasets} has to be called with the \\
               same number."
        ),
        call = call
      )
    }
    row <- values[row_number, ]

    simulation <- simulate_from_draw(
      row, row_number, model, layout, population, free, sds, varying,
      pairs, call
    )
    data <- relabel_subjects(simulation$data, group, ids)

    truths <- row[rank]
    if (length(subject_names) > 0L) {
      deviations <- sbc_subject_truths(simulation$truth, group, ids)
      check_variable_names(names(deviations), subject_names, call = call)
      truths[subject_names] <- deviations[subject_names]
    }
    check_variable_names(names(truths), rank, call = call)
    list(variables = as.list(truths), generated = data)
  }

  SBC::SBC_generator_function(f, future.chunk.size = Inf)
}

check_sbc_generator <- function(generator, call = rlang::caller_env()) {
  if (is.null(generator)) {
    return(invisible(NULL))
  }
  if (!is.function(generator)) {
    cli::cli_abort(
      c(
        "{.arg generator} must be a function or {.code NULL}, \\
         not {.obj_type_friendly {generator}}.",
        i = "{.fn sbc} calls it as {.code generator(draws, data)}."
      ),
      call = call
    )
  }
  arguments <- names(formals(generator))
  if (!"..." %in% arguments && length(arguments) < 2L) {
    cli::cli_abort(
      c(
        "{.arg generator} takes {length(arguments)} argument{?s}, and \\
         {.fn sbc} calls it as {.code generator(draws, data)}.",
        i = "{.arg draws} is one prior draw as a named numeric vector \\
             under the fit's own draw names; {.arg data} is the layout \\
             frame."
      ),
      call = call
    )
  }
  invisible(NULL)
}

# a user generator gets every `b_`, `sd_`, `cor_` and `r_` draw of the free
# parameters (`take`), read from the fit's names since the formula may have any
# shape; less than the fit has a prior on would give silently wrong ranks.
sbc_generator_sets <- function(model, groups, group, level, available,
                               named = NULL, call = rlang::caller_env()) {
  has_group <- !is.null(groups$group)
  classes <- c("population", "sd", "cor", "subject")
  patterns <- sbc_variables(
    model, if (has_group) group else NULL, classes,
    broad = TRUE, named = named, call = call
  )
  pattern_levels <- sbc_variable_levels(patterns)
  matched <- lapply(patterns, function(p) grep(p, available, value = TRUE))
  names_of <- function(lvls) {
    unique(unlist(matched[pattern_levels %in% lvls], use.names = FALSE))
  }
  found <- vapply(
    classes, function(lvl) length(names_of(lvl)) > 0L, logical(1)
  )

  if (!found[["population"]]) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    looked <- unname(patterns[pattern_levels == "population"])
    cli::cli_abort(
      c(
        "No draw of the prior fit is a population-level draw of a free \\
         parameter.",
        x = "Looked for: {.val {looked}}.",
        i = "The fit has: {.val {available}}.",
        i = "Please report it at \\
             {.url https://github.com/GidonFrischkorn/bmmtools/issues}."
      ),
      call = call
    )
  }

  # nolint start: object_usage_linter. Used by cli's glue interpolation.
  prefixes <- c(
    sd = paste0("sd_", group, "__"),
    cor = paste0("cor_", group, "__"),
    subject = paste0("r_", group, "__")
  )
  # nolint end
  dropped <- character(0)
  for (lvl in level) {
    if (found[[lvl]]) next
    dropped <- c(dropped, lvl)
    reason <- if (!has_group) {
      "no parameter of the formula has a group term, so the fit has no \\
       between-subject draws"
    } else {
      "the prior fit has no {.field {prefixes[[lvl]]}} draws"
    }
    cli::cli_inform(c(
      paste0("Dropping the {.val {lvl}} level: ", reason, "."),
      i = "The other levels are ranked as asked."
    ))
  }
  rank <- setdiff(level, dropped)

  list(
    take = names_of(classes[found]),
    rank = names_of(rank),
    level = rank
  )
}

# the response columns and the grouping column must be there, or brms says so
# only after the prior fit and a compile. At the subject level the column also
# carries the layout's labels, or SBC cannot match the truths.
check_generated_data <- function(generated, row_number, model, group,
                                 needs_group, ids, subject_ranked,
                                 call = rlang::caller_env()) {
  if (!is.data.frame(generated)) {
    cli::cli_abort(
      c(
        "{.arg generator} returned {.obj_type_friendly {generated}} for \\
         data set {row_number}, not a data frame.",
        i = "It is called as {.code generator(draws, data)} and returns \\
             the data frame to fit."
      ),
      call = call
    )
  }
  needed <- c(
    model_response_columns(model),
    if (needs_group) group
  )
  missing <- setdiff(needed, names(generated))
  if (length(missing) > 0L) {
    # nolint start: object_usage_linter. Used by cli's glue interpolation.
    responses <- model_response_columns(model)
    returned <- names(generated)
    # nolint end
    cli::cli_abort(
      c(
        "The data {.arg generator} returned for data set {row_number} \\
         lack the column{?s} {.val {missing}}.",
        i = "It returned {.val {returned}}.",
        i = "The model's response column{?s}: {.val {responses}}.",
        i = if (needs_group) "The grouping column: {.val {group}}."
      ),
      call = call
    )
  }
  if (subject_ranked) {
    labels <- unique(as.character(generated[[group]]))
    if (!setequal(labels, ids)) {
      cli::cli_abort(
        c(
          "The data {.arg generator} returned for data set {row_number} \\
           carry other subject labels than {.arg data}.",
          x = "Returned: {.val {labels}}.",
          x = "The prior fit's labels: {.val {ids}}.",
          i = "The subject level names its truths after the prior fit's \\
               labels, so the data set fits have to use the same ones, \\
               or {.pkg SBC} would have nothing to rank them against."
        ),
        call = call
      )
    }
  }
  invisible(generated)
}

# the row goes to `generator(draws, data)` as a named numeric vector and is
# never interpreted; the ranked entries of the same row are emitted as
# `variables`, so truth names equal the fit's draw names for any formula
sbc_user_generator <- function(draws, rank, generator, data, model, layout,
                               group, needs_group,
                               call = rlang::caller_env()) {
  draws <- posterior::as_draws_matrix(draws)
  values <- matrix(
    as.numeric(draws),
    nrow = posterior::ndraws(draws),
    dimnames = list(NULL, posterior::variables(draws))
  )
  subject_ranked <- any(grepl(
    paste0("^r_", escape_regex(group), "__"), rank
  ))

  state <- rlang::env(row = 0L) # nolint: object_usage_linter. Used in `f`.
  f <- function() {
    state$row <- state$row + 1L
    row_number <- state$row
    if (row_number > nrow(values)) {
      cli::cli_abort(
        c(
          "The generator has only {nrow(values)} prior draw{?s} and was \\
           asked for a {row_number}{.strong th} data set.",
          i = "{.fn sbc} draws exactly {.arg n_sims} rows, so \\
               {.fn SBC::generate_datasets} has to be called with the \\
               same number."
        ),
        call = call
      )
    }
    row <- values[row_number, ]

    generated <- tryCatch(
      generator(row, data),
      error = function(e) {
        # nolint next: object_usage_linter. Used by cli's glue interpolation.
        shown <- paste0(names(row), " = ", format(row, digits = 4))
        cli::cli_abort(
          c(
            "{.arg generator} failed on data set {row_number}.",
            x = "The draw was: {.val {shown}}.",
            i = "These are values the {.emph prior} allows, on the link \\
                 scale, not values anyone would fit."
          ),
          parent = e, call = call
        )
      }
    )
    check_generated_data(
      generated, row_number, model, group, needs_group, layout$ids,
      subject_ranked,
      call = call
    )

    variables <- as.list(row[rank])
    check_variable_names(names(variables), rank, call = call)
    list(variables = variables, generated = generated)
  }

  SBC::SBC_generator_function(f, future.chunk.size = Inf)
}

check_sbc_accept <- function(accept, call = rlang::caller_env()) {
  if (is.null(accept)) {
    return(invisible(NULL))
  }
  if (!is.function(accept)) {
    cli::cli_abort(
      c(
        "{.arg accept} must be a function or {.code NULL}, \\
         not {.obj_type_friendly {accept}}.",
        i = "{.fn sbc} calls it as {.code accept(data)} on each \\
             generated data set."
      ),
      call = call
    )
  }
  arguments <- names(formals(accept))
  if (length(arguments) != 1L && !"..." %in% arguments) {
    cli::cli_abort(
      c(
        "{.arg accept} takes {length(arguments)} argument{?s}, and \\
         {.fn sbc} calls it as {.code accept(data)}.",
        i = "It reads the generated data alone: a rule that read the \\
             draw or the fit would bias the ranks of the data sets it \\
             keeps."
      ),
      call = call
    )
  }
  invisible(NULL)
}

# a refused data set goes with its prior draw: ranks stay uniform on the joint
# restricted to a data region, and redrawing data for the same draw leaves that
# joint (Modrák et al., Bayesian Analysis 20(2), 2025, section 3.2, Theorem 5).
sbc_accept_generator <- function(inner, accept, n_draws,
                                 call = rlang::caller_env()) {
  # 2023 online first, as on the help page; SBC calls the generator `n_sims`
  # times in one process, so the count in `record` is the count of the run
  record <- rlang::env(n_generated = 0L, rejected = integer())
  f <- function() {
    repeat {
      if (record$n_generated >= n_draws) {
        # nolint next: object_usage_linter. Used by cli's glue interpolation.
        kept <- n_draws - length(record$rejected)
        cli::cli_abort(
          c(
            "{.arg accept} refused {length(record$rejected)} of the \\
             {n_draws} prior draw{?s}, and {kept} data set{?s} \\
             {?was/were} kept before they ran out.",
            i = "Raise {.arg iter} or {.arg chains} of the prior fit, or \\
                 lower {.arg n_sims}."
          ),
          call = call
        )
      }
      out <- do.call(inner$f, inner$args)
      record$n_generated <- record$n_generated + 1L
      position <- record$n_generated
      verdict <- tryCatch(
        accept(out$generated),
        error = function(e) {
          cli::cli_abort(
            "{.arg accept} failed on data set {position}.",
            parent = e, call = call
          )
        }
      )
      if (!rlang::is_bool(verdict)) {
        cli::cli_abort(
          c(
            "{.arg accept} returned {.obj_type_friendly {verdict}} for \\
             data set {position}.",
            i = "It must return TRUE or FALSE: a rule that cannot say \\
                 would keep or drop the data set by accident."
          ),
          call = call
        )
      }
      if (verdict) {
        return(out)
      }
      record$rejected <- c(record$rejected, position)
    }
  }
  list(
    generator = SBC::SBC_generator_function(f, future.chunk.size = Inf),
    record = record
  )
}

# the lambda takes `cores` because `cores_arg = "cores"` makes
# `SBC_fit.SBC_backend_function()` put it into the call; the returned `bmmfit`
# is read by SBC's own `brmsfit` methods, so no backend class is needed
sbc_backend <- function(formula, model, prior, dots, fitter, ranked) {
  # SBC fits on the user's future plan, whose workers inherit no option
  state <- session_fit_state(dots$backend)
  fit_one <- function(generated, cores) {
    local_fit_state(state)
    differ <- fit_versions_differ(state$versions, dots$backend)
    if (!is.null(differ)) {
      cli::cli_abort(c(
        "A data set's fit would run on other software than the session's.",
        x = "{differ}.",
        i = "Give the workers the session's bmm, brms and Stan toolchain."
      ))
    }
    fit <- rlang::exec(
      fitter,
      formula = formula, data = generated, model = model, prior = prior,
      cores = cores, !!!dots
    )
    if (!is.object(fit)) {
      return(fit)
    }
    # SBC drops the fit after reading it, so the per-chain values are
    # computed here; SBC's diagnostics generic carries them out through
    # the method of the prepended class, and every other SBC generic
    # reaches the fitter's own methods through inheritance
    row <- tryCatch(
      sbc_chain_row(posterior::as_draws_array(fit), ranked),
      error = function(e) sbc_chain_row(NULL, ranked)
    )
    attr(fit, "bmmtools_chains") <- row
    class(fit) <- c("bmmtools_sbc_fit", oldClass(fit))
    fit
  }
  SBC::SBC_backend_function(
    fit_one,
    generated_arg = "generated", cores_arg = "cores"
  )
}

# Rhat and ESS of the ranked variables over each chain of one fit. SBC's own
# statistic reads the chains joined end to end and misses chains that settle
# in different places; a variable without a value leaves the fit's value NA.
sbc_chain_row <- function(draws, variables) {
  values <- c(rhat = NA_real_, ess_bulk = NA_real_, ess_tail = NA_real_)
  if (!is.null(draws)) {
    variables <- intersect(variables, posterior::variables(draws))
  }
  if (!is.null(draws) && length(variables) > 0L) {
    measures <- posterior::summarise_draws(
      posterior::subset_draws(draws, variable = variables),
      posterior::default_convergence_measures()
    )
    values <- c(
      rhat = max(measures$rhat), ess_bulk = min(measures$ess_bulk),
      ess_tail = min(measures$ess_tail)
    )
  }
  data.frame(
    chains_max_rhat = values[["rhat"]],
    chains_min_ess_bulk = values[["ess_bulk"]],
    chains_min_ess_tail = values[["ess_tail"]]
  )
}

# SBC keeps a fit's backend diagnostics when it drops the fit, so the
# per-chain row rides along there; sbc() moves it out again
#' @exportS3Method SBC::SBC_fit_to_diagnostics
SBC_fit_to_diagnostics.bmmtools_sbc_fit <- function(fit, fit_output,
                                                    fit_messages,
                                                    fit_warnings) {
  out <- NextMethod()
  row <- attr(fit, "bmmtools_chains")
  if (!is.null(out)) {
    out[names(row)] <- row
    row <- out
  }
  class(row) <- c("bmmtools_sbc_carried", oldClass(row))
  row
}

# compute_SBC() reports every backend diagnostic it has no type for as an
# unknown one when the run ends, before sbc() can move the carried columns out
#' @exportS3Method SBC::diagnostic_types
diagnostic_types.bmmtools_sbc_carried <- function(diags) {
  types <- NextMethod()
  carried <- names(sbc_chain_row(NULL, character()))
  types[carried] <- rep(list(SBC::skip_diagnostic()), length(carried))
  types
}

# bmmtools' Rhat 1.05 and SBC's 1.01 apply to the same fits: the warning states
# one, names the other. `results$default_diagnostics` survives
# `keep_fits = FALSE`. `check_convergence()`'s `ess_bulk_min = 400` is left out.
sbc_diagnostics <- function(results, rhat_max = 1.05,
                            ess_to_rank_min = 0.5, chains = NULL) {
  # no bulk-ESS bar: SBC-length fits are short and it would fire on nearly
  # every run
  out <- sbc_check_counts(
    results$default_diagnostics, rhat_max, ess_to_rank_min
  )
  # The per-chain table is a second reading. A fit without a value there
  # (draws that could not be read) is left out of its statistic's count,
  # and the line says over how many fits the count was made.
  by_chain <- NULL
  has_values <- is.data.frame(chains) &&
    !all(is.na(chains$max_rhat) & is.na(chains$min_ess_to_rank))
  if (isTRUE(has_values) && !is.na(out$n_fits)) {
    by_chain <- sbc_check_counts(chains, rhat_max, ess_to_rank_min)
  }
  chain_failed <- if (!is.null(by_chain)) {
    by_chain$n_high_rhat + by_chain$n_low_ess_to_rank
  } else {
    0L
  }
  sbc_failed <- out$n_high_rhat + out$n_low_ess_to_rank + out$n_missing
  if (is.na(sbc_failed) || (sbc_failed == 0L && chain_failed == 0L)) {
    return(out)
  }
  # SBC's own bullets are left out when only the chains failed, so that
  # the warning does not list zeros beside a failure
  sbc_flags <- sbc_failed > 0L
  chain_line <- NULL
  differs <- !is.null(by_chain) && !identical(
    c(by_chain$n_high_rhat, by_chain$n_low_ess_to_rank),
    c(out$n_high_rhat, out$n_low_ess_to_rank)
  )
  if (differs) {
    n_rhat <- sum(!is.na(chains$max_rhat))
    n_ess <- sum(!is.na(chains$min_ess_to_rank))
    parts <- c(
      if (n_rhat > 0L) {
        paste0(
          "Rhat above ", rhat_max, " in ", by_chain$n_high_rhat, " of ",
          n_rhat
        )
      },
      if (n_ess > 0L) {
        paste0(
          "tail ESS below ", ess_to_rank_min, " of the maximum rank in ",
          by_chain$n_low_ess_to_rank, " of ", n_ess
        )
      }
    )
    chain_line <- paste0(
      "Read over each fit's own chains instead of the joined draws, among ",
      "the fits with per-chain values: ", paste(parts, collapse = ", "), "."
    )
  }

  cli::cli_warn(
    c(
      "{out$n_fits} fit{?s} of the calibration, and some did not converge.",
      x = if (sbc_flags) {
        "{out$n_high_rhat} {?has/have} an Rhat above {rhat_max}."
      },
      x = if (sbc_flags) {
        "{out$n_low_ess_to_rank} {?has/have} a tail ESS below \\
         {ess_to_rank_min} of the maximum rank, which skews the ranks \\
         themselves."
      },
      x = if (out$n_missing > 0L) {
        "{out$n_missing} {?has/have} no Rhat or no ESS at all."
      },
      x = chain_line,
      i = "{.pkg SBC}'s own {.fn summary} uses the stricter Rhat 1.01; \\
           these counts are against {.pkg bmmtools}' {rhat_max}.",
      i = "Fit with {.code keep_fits = TRUE} and run \\
           {.fn check_convergence} per fit to see which."
    ),
    class = "bmmtools_sbc_diagnostics"
  )
  out
}

# The per-fit checks counted over a table with one row per fit and the
# columns `max_rhat` and `min_ess_to_rank`, SBC's or the chains' alike; a fit
# failing two checks counts in both, and a missing value is a failed check
sbc_check_counts <- function(fits, rhat_max, ess_to_rank_min) {
  out <- list(
    n_fits = NA_integer_,
    rhat_max = rhat_max,
    ess_to_rank_min = ess_to_rank_min,
    n_high_rhat = NA_integer_,
    n_low_ess_to_rank = NA_integer_,
    n_missing = NA_integer_
  )
  needed <- c("max_rhat", "min_ess_to_rank")
  if (!is.data.frame(fits) || !all(needed %in% names(fits))) {
    return(out)
  }
  out$n_fits <- nrow(fits)
  out$n_high_rhat <- sum(fits$max_rhat > rhat_max, na.rm = TRUE)
  out$n_low_ess_to_rank <- sum(
    fits$min_ess_to_rank < ess_to_rank_min,
    na.rm = TRUE
  )
  out$n_missing <- sum(is.na(fits$max_rhat) | is.na(fits$min_ess_to_rank))
  out
}

# `sbc_layout()` counts with `table()`, which drops `NA` without saying so: a
# missing id would shrink the simulated study below the one described
check_group_ids <- function(data, group, call = rlang::caller_env()) {
  if (!group %in% names(data)) {
    return(invisible(data))
  }
  # nolint next: object_usage_linter. Used by cli's glue interpolation.
  missing <- sum(is.na(data[[group]]))
  if (missing > 0L) {
    cli::cli_abort(
      c(
        "{.arg data} has {missing} row{?s} whose {.val {group}} is \\
         {.code NA}.",
        i = "The layout is counted per subject, and a missing id would \\
             be dropped from that count without changing the design \\
             {.fn sbc} then simulates."
      ),
      call = call
    )
  }
  invisible(data)
}

check_sbc_args <- function(prior, seed, fitter, cache_mode, cache_location,
                           call = rlang::caller_env()) {
  if (!is.null(prior) && !inherits(prior, "brmsprior")) {
    cli::cli_abort(
      c(
        "{.arg prior} must be a {.cls brmsprior} or {.code NULL}, \\
         not {.obj_type_friendly {prior}}.",
        i = "{.fn sbc} calibrates one prior. {.fn prior_check} is what \\
             compares prior sets."
      ),
      call = call
    )
  }
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L)) {
    cli::cli_abort(
      "{.arg seed} must be a single number or {.code NULL}.",
      call = call
    )
  }
  fit_rng_seed(seed, call = call)
  if (!is.null(fitter) && !is.function(fitter)) {
    cli::cli_abort(
      "{.arg .fitter} must be a function, \\
       not {.obj_type_friendly {fitter}}.",
      call = call
    )
  }
  if (identical(cache_mode, "results") && is.null(cache_location)) {
    cli::cli_abort(
      c(
        "{.arg cache_location} is needed when \\
         {.code cache_mode = \"results\"}.",
        i = "It is the directory {.pkg SBC} writes each fit's result to."
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' Check that a model's implementation is calibrated
#'
#' Simulation-based calibration (Talts et al. 2018; Modrák et al. 2023)
#' is the check that a model's likelihood, its Stan code and its
#' post-processing agree with each other. If they do, the rank of a
#' parameter drawn from the prior, among the posterior draws of a fit to
#' data simulated from that draw, is uniform over the simulations. A
#' rank histogram that is not flat says the implementation is wrong; a
#' flat one says nothing about whether the model is a good one.
#'
#' `sbc()` computes no ranks. It fits the prior once, turns its draws
#' into data sets through [simulate_recovery()], builds the backend that
#' fits each of them, and hands both to `SBC::compute_SBC()`. What comes
#' back is SBC's own `SBC_results`, so `SBC::plot_rank_hist()`,
#' `SBC::plot_ecdf_diff()`, `SBC::plot_coverage()` and `results$stats`
#' all work as SBC documents them.
#'
#' @param model A `bmmodel`, built with the column names `data` uses.
#' @param formula The `bmmformula` under check. Without a `generator`,
#'   every parameter formula must be intercept-only, with or without one
#'   `(1 | id)` or `(1 | p | id)` term --- the shapes
#'   [recovery_formula()] writes. Anything else is an error naming the
#'   term: the default generator maps a prior draw onto
#'   [simulate_recovery()]'s arguments, and that map is exact for those
#'   shapes and guesswork for a covariate or a task factor. With a
#'   `generator` any formula works, as long as every parameter that has
#'   a group term has the same one, written as a bare column name. A
#'   custom `m3`'s activation formulas are not parameter formulas: the
#'   check skips them, and the default generator reads them (see
#'   `formula` in [simulate_recovery()]).
#' @param data The design to simulate over, and only that: the subjects
#'   are the unique values of the grouping column and the trials are the
#'   rows each of them has. The response values are ignored, because the
#'   generator replaces them. Without a `generator`, every subject must
#'   have the same number of rows. The simulated data sets carry the
#'   same subject labels as `data`, which is what lets a subject truth
#'   meet its own `r_` draw. Without a `generator`, a model whose built-in
#'   generator reads a trial design (see `trial_design` in
#'   [simulate_recovery()]) takes it from `data`: the columns that
#'   generator reads, per subject and in `data`'s order, so every
#'   simulated data set has the trials of `data`. So does a count model
#'   (`sdt_yn`, `sdt_mafc`, `sdt_ranking`, `ezdm`, `m3` with numbers of
#'   options): each simulated row holds the trials its row of `data`
#'   holds, read from the model's `n_trials` column, or for `m3` and
#'   `sdt_ranking` from the row's total over the response columns, and
#'   rows may hold different numbers; `sdt_ranking` whose `m` names a
#'   column also keeps each row's set size. A count that cannot be
#'   simulated (not a whole number, or below 3 for `ezdm`) is an error
#'   before the prior is fitted. With a `generator`,
#'   `data` is handed to it as it is, columns and all.
#' @param prior A `brmsprior`, or `NULL` for bmm's defaults. This is the
#'   prior that is calibrated, so `NULL` calibrates bmm's own. A list is
#'   an error: [prior_check()] is what compares prior sets.
#' @param n_sims How many data sets to simulate and fit. Twenty is enough
#'   to see a run through; a verdict needs enough ranks to read a
#'   histogram over about twenty bins, which is what the default is for.
#'   **It is also `n_sims` model fits**, so a default run is hours of
#'   Stan and belongs in a script rather than at a prompt.
#' @param level Which draws are ranked: `"population"` the
#'   `b_<par>_Intercept` draws, `"sd"` the `sd_<group>__<par>_Intercept`
#'   draws, `"cor"` the `cor_<group>__…` draws and `"subject"` the
#'   `r_<group>__<par>[<id>,Intercept]` draws, one per subject and
#'   varying parameter. `"population"` cannot be dropped. A level the
#'   formula cannot produce --- `"sd"` or `"subject"` without a group
#'   term, `"cor"` without a correlated one --- is dropped with a
#'   message.
#'
#'   `"subject"` is off by default because it adds `n_subjects` times the
#'   number of varying parameters to the variables SBC ranks and plots:
#'   twenty subjects and two parameters are forty more rank histograms.
#'   It is the level that checks the partial pooling, and the one where a
#'   units error would show --- see Details.
#'
#'   `level` selects what is **ranked**, not what is **drawn**:
#'   everything the formula implies is always drawn from the prior and
#'   simulated from, because the ranks are only uniform when the data
#'   come from the joint prior. Holding the between-subject SDs at zero
#'   while the fitted model has a prior on them would take the
#'   population ranks down with it.
#'
#'   With a `generator`, each level means **every** draw of that class
#'   for the model's free parameters, read off the prior fit rather than
#'   built from the formula: `"population"` every `b_<par>_*` (so a
#'   cell-means formula's `b_kappa_task1` and a covariate's
#'   `b_kappa_cond`), `"sd"` every `sd_<group>__<par>_*`, `"cor"` every
#'   `cor_<group>__*` and `"subject"` every `r_<group>__<par>[*]`. A
#'   level the prior fit has no draw of is dropped with a message.
#' @param generator `NULL` simulates each data set with
#'   [simulate_recovery()], which is exact for the intercept-only
#'   formulas above and requires them. A model with no built-in
#'   generator, such as a circular version the adapters do not
#'   simulate, is then an error before the prior fit. A function lifts that
#'   restriction: it is called once per data set as
#'   `generator(draws, data)`, where `draws` is that data set's prior
#'   draw as a **named numeric vector under the fit's own draw names**
#'   --- every `b_`, `sd_`, `cor_` and `r_` draw of the free parameters,
#'   whether or not it is ranked, because a generator handed less than
#'   the fit puts a prior on would simulate from a point mass where the
#'   fit has a prior --- and `data` is `data` as given. It returns the
#'   data frame to fit, which must carry the model's response columns
#'   and, when the formula has a group term, the grouping column with
#'   the labels of `data` if the subject level is ranked. bmmtools never
#'   interprets the row, so the truth names equal the draw names by
#'   construction. Note that brms's `r_` draws are deviations from the
#'   intercept: a generator that builds a subject's value adds them to
#'   the population value itself.
#' @param accept `NULL` keeps every data set. A function is called as
#'   `accept(data)` on each generated data set and returns `TRUE` to keep
#'   it or `FALSE` to refuse it; a refused data set is dropped **together
#'   with its prior draw**, and the next draw is taken, until `n_sims`
#'   are kept (see "Refused data sets"). It reads the data alone.
#' @param ... Passed to the fitter, for the prior fit and for every data
#'   set fit: `chains`, `iter`, `backend`, `init`, `control`. `cores`,
#'   `sample_prior`, `file`, `file_refit` and `file_compress` are
#'   refused, each with a message saying where it belongs. Use cmdstanr
#'   as the `backend` (or none, with cmdstanr installed and no
#'   `brms.backend` option): it compiles the
#'   model once for every data set, while rstan compiles again for each
#'   fit, 19 to 23 s per fit in a measurement on `mixture2p`; see
#'   "Backend" in [recovery_grid()], which also names
#'   `options(cmdstanr_write_stan_file_dir = )` for runs resumed in a new
#'   session.
#' @param seed Applied around the prior-draw subsample and around
#'   `SBC::generate_datasets()`, so the same seed gives the same data
#'   sets, and passed to the fitter of the prior fit, where it enters
#'   [fit_cached()]'s key. `NULL` leaves the random number generator
#'   alone and is recorded as `NA`. The data set fits take no seed of
#'   their own, since one seed across fits would correlate them; SBC's
#'   `future.seed` gives each its own stream, and those streams start
#'   from `seed`, because `SBC::compute_SBC()` runs under it. So the
#'   same seed gives the same fits and ranks too, except for results
#'   SBC's own cache (`cache_mode = "results"`) reuses from a run made
#'   before bmmtools seeded them.
#' @param file Where to cache the **prior fit**, as in [prior_check()].
#'   `NULL` uses a temporary file. The data set fits are cached by SBC
#'   through `cache_mode`, not by [fit_cached()].
#' @param refit Passed to [fit_cached()] for the prior fit.
#' @param cores_per_fit Cores for each data set fit. `NULL` leaves
#'   `SBC::compute_SBC()`'s own default.
#' @param thin_ranks Thinning before ranking. `NULL` leaves SBC's default
#'   for a function backend.
#' @param keep_fits `TRUE` keeps every fit in the result, which is
#'   hundreds of MB for a default run. `FALSE` still keeps the ranks and
#'   the convergence diagnostics.
#' @param cache_mode,cache_location Passed to `SBC::compute_SBC()`.
#'   `"results"` needs a `cache_location`.
#' @param .fitter The fitting function, `bmm::bmm()` by default. Used for
#'   the prior fit and inside the backend; tests inject a stand-in so
#'   that nothing is compiled.
#'
#' @return `SBC::compute_SBC()`'s `SBC_results`, unchanged apart from one
#'   attribute, `bmmtools_sbc`, holding `model`, `n_sims`, `level`,
#'   `variables` (the draw names that were ranked), `seed` (`NA` when
#'   none was given), `prior` (`brms::prior_summary()` of the prior fit,
#'   which is what the draws came from), `layout`, `diagnostics`,
#'   `chains`,
#'   `generator` (`"simulate_recovery"` or `"user"`),
#'   `generator_source` (the default generator's source, `"adapter:<name>"`
#'   or `"bmm::simulate_data"`; absent for your own generator) and `accept`:
#'   `NULL` without a rule, otherwise a list of `rule` (the function's
#'   text), `n_generated`, `n_rejected` and `rejected` (the positions,
#'   in generation order, of the refused data sets).
#'
#'   `chains` is a tibble with one row per fit SBC holds statistics for
#'   (the rows of `results$default_diagnostics`): `sim_id`, `max_rhat`,
#'   `min_ess_bulk`, `min_ess_tail` and `min_ess_to_rank`. These are the
#'   largest Rhat and the smallest bulk and tail ESS over the ranked
#'   variables, each computed over the fit's chains by
#'   `posterior::summarise_draws()`, and the tail ESS divided by the
#'   maximum rank, as SBC divides it. SBC's own `default_diagnostics`
#'   compute the same quantities on a fit's draws joined into one sequence,
#'   so chains that settle in different places can pass them; the
#'   per-chain Rhat shows them. A variable without a value (a constant,
#'   say) leaves its fit's values `NA`, and so does a fit whose draws
#'   `posterior::as_draws_array()` cannot read. [validation_plan()]'s
#'   criterion `sbc_diagnostics_source` chooses which of the two tables
#'   the SBC verdict counts.
#'
#' @details
#' Two convergence bars apply to the same fits. bmmtools warns once on
#' its own Rhat 1.05 (see [check_convergence()]) together with SBC's
#' rank-ESS 0.5, records both counts in the attribute, and names SBC's
#' stricter Rhat 1.01 in the message. An ESS below half the maximum rank
#' skews the ranks themselves, which is why it is a bar here and not
#' only a diagnostic.
#'
#' The subject truths are **deviations**. brms's `r_` draws are
#' deviations from the intercept, while [simulate_recovery()]'s
#' `truth$subjects` are absolute values, so the generator emits each
#' subject's value minus that data set's population value, on the link
#' scale, under the label the subject has in `data`. The subject values
#' themselves are not read off the prior draw: they are drawn by
#' [simulate_recovery()] from the drawn SDs and correlations, which is
#' the same conditional the prior puts on them.
#'
#' @section Refused data sets:
#' A calibration can be confined to a region of the data space: the ranks
#' of a correct implementation are uniform among the simulations whose
#' data fall in any subset of that space (Modrák et al., section 3.2), so
#' a rule that reads the simulated data and nothing else keeps the check
#' valid on the data sets it keeps. Two things follow. A refused data set
#' takes its draw with it: drawing new data for the same draw until it
#' passes calibrates against another distribution, under which even a
#' correct model's ranks are not uniform. And the calibration speaks for
#' the kept region only, whose draws are no longer distributed as the
#' prior: say what the rule refuses and how often.
#'
#' With `accept`, the draws are the whole prior fit: first the `n_sims`
#' draws a run without a rule uses under the same `seed`, in its order,
#' then the others in random order. A rule that refuses nothing therefore
#' changes nothing. A run whose rule refuses so many that the prior fit
#' runs out is an error.
#'
#' @references
#' Talts, S., Betancourt, M., Simpson, D., Vehtari, A., & Gelman, A.
#' (2018). Validating Bayesian inference algorithms with simulation-based
#' calibration. \doi{10.48550/arXiv.1804.06788}
#'
#' Modrák, M., Moon, A. H., Kim, S., Bürkner, P.-C., Huurre, N.,
#' Faltejsková, K., Gelman, A., & Vehtari, A. (2023). Simulation-based
#' calibration checking for Bayesian computation: The choice of test
#' quantities shapes sensitivity. *Bayesian Analysis*.
#' \doi{10.1214/23-BA1404}
#'
#' @examples
#' \dontrun{
#' model <- bmm::mixture2p(resp_error = "y")
#' results <- sbc(
#'   model,
#'   recovery_formula(model),
#'   data.frame(id = rep(1:20, each = 50), y = 0),
#'   n_sims = 20,
#'   chains = 2, iter = 500, backend = "cmdstanr",
#'   seed = 1
#' )
#' SBC::plot_rank_hist(results)
#' attr(results, "bmmtools_sbc")$variables
#'
#' # any formula, with a generator that reads the draw row itself: here a
#' # condition effect on kappa, so `draws` carries `b_kappa_cond` too
#' design <- data.frame(
#'   id = rep(1:20, each = 50), cond = rep(c(-0.5, 0.5), 500), y = 0
#' )
#' generate <- function(draws, data) {
#'   # one call per subject and condition: rmixture2p() takes scalars
#'   cells <- split(seq_len(nrow(data)), list(data$id, data$cond))
#'   for (rows in cells) {
#'     id <- data$id[[rows[[1]]]]
#'     cond <- data$cond[[rows[[1]]]]
#'     kappa <- exp(
#'       draws[["b_kappa_Intercept"]] + draws[["b_kappa_cond"]] * cond +
#'         draws[[paste0("r_id__kappa[", id, ",Intercept]")]]
#'     )
#'     p_mem <- plogis(
#'       draws[["b_thetat_Intercept"]] +
#'         draws[[paste0("r_id__thetat[", id, ",Intercept]")]]
#'     )
#'     data$y[rows] <- bmm::rmixture2p(
#'       length(rows),
#'       kappa = kappa, p_mem = p_mem
#'     )
#'   }
#'   data
#' }
#' results <- sbc(
#'   model,
#'   bmm::bmf(kappa ~ 1 + cond + (1 | id), thetat ~ 1 + (1 | id)),
#'   design,
#'   generator = generate,
#'   n_sims = 20,
#'   chains = 2, iter = 500, backend = "cmdstanr"
#' )
#' }
#'
#' @export
sbc <- function(model,
                formula,
                data,
                prior = NULL,
                n_sims = 100,
                level = c("population", "sd"),
                generator = NULL,
                accept = NULL,
                ...,
                seed = NULL,
                file = NULL,
                refit = c("on_change", "never", "always"),
                cores_per_fit = NULL,
                thin_ranks = NULL,
                keep_fits = FALSE,
                cache_mode = c("none", "results"),
                cache_location = NULL,
                .fitter = NULL) {
  rlang::check_installed(
    c("SBC", "posterior"), "to run simulation-based calibration."
  )
  check_model(model)
  level <- rlang::arg_match(
    level, c("population", "sd", "cor", "subject"),
    multiple = TRUE
  )
  refit <- rlang::arg_match(refit)
  cache_mode <- rlang::arg_match(cache_mode)
  n_sims <- check_count(n_sims, "n_sims")
  if (!"population" %in% level) {
    cli::cli_abort(c(
      "{.arg level} must include {.val population}.",
      i = "The population parameters are the ones every model has, and a \\
           calibration that ranks none of them checks nothing."
    ))
  }
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}."
    )
  }
  check_sbc_args(prior, seed, .fitter, cache_mode, cache_location)
  check_sbc_generator(generator)
  check_sbc_accept(accept)
  # before the prior fit, which is a Stan run: found later, inside
  # simulate_from_draw(), a model with no generator would be reported as
  # a prior too wide to simulate from
  if (is.null(generator) && is.null(default_generator(model))) {
    abort_no_generator(model, call = rlang::current_env())
  }
  dots <- rlang::list2(...)
  check_sbc_dots(dots)

  # with a user generator the formula may have any shape, so only its
  # group term is read; the default generator needs the whole check
  user <- !is.null(generator)
  groups <- if (user) {
    sbc_formula_groups(formula)
  } else {
    check_sbc_formula(sbc_parameter_formulas(formula, model))
  }
  group <- groups$group %||% "id"
  check_group_ids(data, group)
  layout <- sbc_layout(data, group, balanced = !user)
  # checked before the prior fit, so a design error is not blamed on a prior
  # draw
  if (!user) layout$trial_design <- sbc_trial_design(data, model, layout)
  # the custom m3's activations are in the formula under check
  if (!user && adapter_reads_formula(model)) {
    layout$formula <- check_generator_formula(formula, model, adapter = TRUE)
  }
  # sbc() has no `pars`: the formula's parameters choose the member of an
  # alternative group, and the draw patterns follow it
  named <- names(formula)
  check_alternatives(model, named, "formula")
  sets <- if (!user) sbc_pattern_sets(model, groups, group, level, named)

  check_improper_priors(formula, data, model, list(sbc = prior))
  base <- file %||% tempfile(pattern = "bmmtools-sbc-")
  fit <- prior_fit(
    "sbc", prior, formula, data, model, base, refit, seed, dots, .fitter
  )
  if (user) {
    # every draw first, because which of them are the four classes is
    # read off the fit's own names, not built from the formula
    draws <- prior_parameter_draws(
      fit, n_sims, c(all = "."),
      seed = seed, everything = !is.null(accept)
    )
    sets <- sbc_generator_sets(
      model, groups, group, level, posterior::variables(draws),
      named = named
    )
    draws <- posterior::subset_draws(draws, variable = sets$take)
    ranked <- sets$rank
  } else {
    draws <- prior_parameter_draws(
      fit, n_sims, sets$take,
      seed = seed, everything = !is.null(accept)
    )
    ranked <- select_variables(sets$rank, posterior::variables(draws))
  }

  fitter <- .fitter
  if (is.null(fitter)) {
    rlang::check_installed("bmm", "to fit the simulated data sets.")
    fitter <- bmm::bmm
  }
  sbc_generator_object <- if (user) {
    sbc_user_generator(
      draws, ranked, generator, data, model, layout, group,
      needs_group = !is.null(groups$group)
    )
  } else {
    sbc_generator(
      draws, ranked, model, layout, groups$correlated, group,
      named = named
    )
  }
  accepting <- if (!is.null(accept)) {
    sbc_accept_generator(
      sbc_generator_object, accept, posterior::ndraws(draws)
    )
  }
  datasets <- with_seed_if(
    seed, SBC::generate_datasets(
      accepting$generator %||% sbc_generator_object, n_sims
    )
  )

  options <- list(
    datasets = datasets,
    backend = sbc_backend(formula, model, prior, dots, fitter, ranked),
    keep_fits = keep_fits,
    cache_mode = cache_mode
  )
  # each NULL option is left out so that SBC's own default applies
  options$cores_per_fit <- cores_per_fit
  options$thin_ranks <- thin_ranks
  options$cache_location <- cache_location
  # SBC's future.seed derives every data set fit's stream from the state
  # it is called in, so the seed makes the fits reproducible too
  results <- with_seed_if(seed, rlang::exec(SBC::compute_SBC, !!!options))

  # the per-chain values leave SBC's backend diagnostics, whose summary()
  # would list each column as an unknown diagnostic; a fit that SBC holds
  # statistics for but whose values did not arrive gets NA
  carried <- results$backend_diagnostics
  columns <- names(sbc_chain_row(NULL, character()))
  fit_ids <- as.integer(results$default_diagnostics$sim_id)
  values <- matrix(
    NA_real_, length(fit_ids), length(columns),
    dimnames = list(NULL, columns)
  )
  if (is.data.frame(carried) && all(columns %in% names(carried))) {
    values[] <- as.matrix(carried[match(fit_ids, carried$sim_id), columns])
    kept <- carried[setdiff(names(carried), columns)]
    oldClass(kept) <- setdiff(oldClass(kept), "bmmtools_sbc_carried")
    # a fitter without diagnostics of its own leaves SBC none;
    # `[<-` keeps the element, as SBC's own result has it
    results["backend_diagnostics"] <- list(
      if (!identical(names(kept), "sim_id")) kept
    )
  }
  # SBC divides by the maximum rank of the thinned draws, as here
  ranks <- results$stats$max_rank[match(fit_ids, results$stats$sim_id)]
  per_chain <- tibble::tibble(
    sim_id = fit_ids,
    max_rhat = values[, "chains_max_rhat"],
    min_ess_bulk = values[, "chains_min_ess_bulk"],
    min_ess_tail = values[, "chains_min_ess_tail"],
    min_ess_to_rank = values[, "chains_min_ess_tail"] / as.double(ranks)
  )
  if (keep_fits) {
    results$fits <- lapply(results$fits, function(fit) {
      if (inherits(fit, "bmmtools_sbc_fit")) {
        oldClass(fit) <- setdiff(oldClass(fit), "bmmtools_sbc_fit")
        attr(fit, "bmmtools_chains") <- NULL
      }
      fit
    })
  }

  attr(results, "bmmtools_sbc") <- list(
    model = model_label(model),
    n_sims = n_sims,
    level = sets$level,
    variables = ranked,
    seed = if (is.null(seed)) NA_real_ else as.double(seed),
    prior = tryCatch(brms::prior_summary(fit), error = function(e) NULL),
    layout = layout,
    diagnostics = sbc_diagnostics(results, chains = per_chain),
    chains = per_chain,
    generator = if (user) "user" else "simulate_recovery",
    accept = if (!is.null(accepting)) {
      list(
        rule = function_key(accept),
        n_generated = accepting$record$n_generated,
        n_rejected = length(accepting$record$rejected),
        rejected = accepting$record$rejected
      )
    }
  )
  # what the default generator drew from; a user's function has no label
  if (!user) {
    attr(results, "bmmtools_sbc")$generator_source <- generator_label(model)
  }
  results
}
