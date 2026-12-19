# The generate layer.
#
# A bmm model plus population values on the link scale become data and
# a truth table. Subject values are drawn on the link scale, converted
# through inverse_link() and handed, one subject at a time, to the
# model's own generator or to one the user supplies.

#' The parameters a model estimates and the ones it fixes
#'
#' Derived from the model's link table and its fixed parameters, as
#' [model_metadata()] reads them: the free set is the linked parameters
#' that are not fixed, which is what `bmm::parameter_info()` gives too.
#'
#' **Alternative parameterizations (D91).** bmm 1.4.1 lists groups of
#' parameters of which a fit estimates exactly one in
#' `model$alternative_parameters` (`sdt_yn` and `sdt_rating`:
#' `c("criterion", "bias")`, measured 2026-10-24). Every member is in
#' `links` and none is fixed, so links minus fixed would make all of them
#' free. Instead one member per group is free: the first member that
#' `named` names, else the group's first, which is bmm's own default. The
#' others are in `unchosen` and are neither free nor fixed. A member is
#' named by its own name or by a task term of it (`bias_task2`).
#' `check_alternatives()` is what refuses naming two members of a group.
#'
#' @param named The names that choose a member: those of `pars`, or a
#'   formula's parameters. `NULL` chooses every group's default.
#' @return A list with `free`, `fixed`, `links`, `fixed_values`,
#'   `alternatives` (the model's groups, `list()` when it has none),
#'   `unchosen` and `candidates` (every parameter a value could be given
#'   to: the free ones and the unchosen members).
#' @noRd
model_parameters <- function(model, named = NULL) {
  info <- model_metadata(model)
  links <- info$links
  fixed <- info$fixed
  candidates <- setdiff(names(links), names(fixed))
  # only members bmm lists as estimated, and only groups with two of them:
  # a malformed entry cannot remove a parameter from the free set
  groups <- lapply(info$alternatives, intersect, candidates)
  groups <- Filter(function(g) length(g) >= 2L, groups)
  unchosen <- character()
  for (group in groups) {
    hits <- group[names_alternative(group, named)]
    chosen <- if (length(hits) > 0L) hits[[1L]] else group[[1L]]
    unchosen <- c(unchosen, setdiff(group, chosen))
  }
  list(
    free = setdiff(candidates, unchosen),
    fixed = names(fixed),
    links = links,
    fixed_values = fixed,
    alternatives = groups,
    unchosen = unchosen,
    candidates = candidates
  )
}

#' A model's groups of alternative parameters
#'
#' Only members bmm also lists as estimated (in `links`, not fixed), and
#' only groups with two of them, so that a malformed entry cannot remove a
#' parameter from the free set.
#'
#' @return A list of character vectors, `list()` when there are none.
#' @noRd
alternative_groups <- function(model) {
  model_parameters(model)$alternatives
}

#' Which members of a group `named` names, by name or by a task term
#' @return A logical vector along `group`.
#' @noRd
names_alternative <- function(group, named) {
  named <- as.character(named)
  named <- named[!is.na(named)]
  vapply(group, function(member) {
    any(named == member | startsWith(named, paste0(member, "_")))
  }, logical(1), USE.NAMES = FALSE)
}

#' Refuse names that give two members of one alternative group
#'
#' bmm's rule, which its formula check enforces in the same words: the
#' members are "alternative parameterizations of the same quantity, so
#' only one of them can be estimated".
#'
#' @param arg The argument the names came from, for the message.
#' @noRd
check_alternatives <- function(model, named, arg = "pars",
                               call = rlang::caller_env()) {
  for (group in alternative_groups(model)) {
    both <- group[names_alternative(group, named)]
    if (length(both) > 1L) {
      cli::cli_abort(
        c(
          "{.arg {arg}} names {.val {both}}, which are alternative \\
           parameterizations of the same quantity, so only one of them \\
           can be estimated.",
          i = "Give one of them; bmm's default is {.val {group[[1L]]}}."
        ),
        call = call
      )
    }
  }
  invisible(named)
}

#' Refuse a user formula that names a member `pars` did not choose (D92)
#'
#' The truth would describe one member and the fit the other. A formula
#' that names neither member estimates bmm's default, the group's first,
#' so it is compared as if it named that one. A formula naming two members
#' of a group is refused in bmm's words first.
#'
#' @param formula A `bmmformula`, or anything whose names are parameters
#'   (`fit_ml()`'s `start`).
#' @param where A prefix for the message, such as `"Grid row 2: "`.
#' @param arg The argument's name, for the message.
#' @noRd
check_formula_member <- function(formula, pars, model, where = "",
                                 arg = "formula",
                                 call = rlang::caller_env()) {
  groups <- alternative_groups(model)
  if (is.null(formula) || length(groups) == 0L) {
    return(invisible(formula))
  }
  check_alternatives(model, names(formula), arg, call = call)
  chosen <- function(group, named) {
    hits <- group[names_alternative(group, named)]
    if (length(hits) > 0L) hits[[1L]] else group[[1L]]
  }
  for (group in groups) {
    # nolint start: object_usage_linter. Used by cli's glue interpolation.
    fitted <- chosen(group, names(formula))
    simulated <- chosen(group, names(pars))
    # nolint end
    if (!identical(fitted, simulated)) {
      cli::cli_abort(
        c(
          paste0(
            where, "{.arg {arg}} estimates {.val {fitted}}, but \\
            {.arg pars} chose its alternative {.val {simulated}}."
          ),
          i = "Only one member of {.val {group}} is estimated, and a \\
               formula that names neither estimates bmm's default \\
               {.val {group[[1L]]}}; the truth and the fit would describe \\
               different quantities.",
          i = "Name {.val {simulated}} in the formula, or omit \\
               {.arg formula} for the default formula."
        ),
        call = call
      )
    }
  }
  invisible(formula)
}

#' Refuse an entry for a member `pars` did not choose
#'
#' For `sds`, `cors`, a formula: anything that names a member of an
#' alternative group when the realised `pars` named another. A member that
#' `pars` names too is not refused, so a reference vector holding every
#' candidate (a component whose `pars` is still a function) passes.
#'
#' @param entries The names to check.
#' @param pars_names The names of `pars`, which chose the members.
#' @param arg What the entries are, for the message (`"{.arg sds}"`).
#' @noRd
check_unchosen <- function(entries, pars_names, model, arg,
                           call = rlang::caller_env()) {
  for (group in alternative_groups(model)) {
    given <- group[names_alternative(group, entries)]
    chosen <- group[names_alternative(group, pars_names)]
    bad <- setdiff(given, chosen)
    if (length(bad) > 0L) {
      chosen <- if (length(chosen) > 0L) chosen[[1L]] else group[[1L]]
      cli::cli_abort(
        c(
          paste0(
            arg, " names {.val {bad}}, an alternative to {.val {chosen}}, \\
            which {.arg pars} chose."
          ),
          i = "Only one member of {.val {group}} is estimated; the truth \\
               and the fit would describe different quantities."
        ),
        call = call
      )
    }
  }
  invisible(entries)
}

#' @noRd
check_model <- function(model, call = rlang::caller_env()) {
  if (!inherits(model, "bmmodel")) {
    cli::cli_abort(
      "{.arg model} must be a {.cls bmmodel}, \\
       not {.obj_type_friendly {model}}.",
      call = call
    )
  }
  invisible(model)
}

#' @noRd
check_count <- function(x, name, minimum = 1, call = rlang::caller_env()) {
  bad <- !is.numeric(x) || length(x) != 1L || is.na(x) || x < minimum ||
    x != round(x)
  if (bad) {
    cli::cli_abort(
      "{.arg {name}} must be a single whole number of at least \\
       {minimum}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  as.integer(x)
}

#' Validate the population values against the model
#'
#' With tasks, `pars` has already been expanded to full terms by
#' `expand_task_values()`, and every free parameter needs a value per task.
#'
#' @noRd
check_pars <- function(pars, model, tasks = NULL, task_col = NULL,
                       call = rlang::caller_env()) {
  bad <- !is.numeric(pars) || is.null(names(pars)) ||
    anyNA(names(pars)) || !all(nzchar(names(pars)))
  if (bad) {
    cli::cli_abort(
      "{.arg pars} must be a named numeric vector of population values \\
       on the link scale.",
      call = call
    )
  }
  check_alternatives(model, names(pars), "pars", call = call)
  info <- model_parameters(model, names(pars))
  info$free <- task_terms(info$free, tasks, task_col)
  known <- c(info$free, info$fixed)
  unknown <- setdiff(names(pars), known)
  if (length(unknown) > 0L) {
    # a custom m3 learns its parameters from the formula at fit time, so
    # without links it has none to give values to
    hint <- if (inherits(model, "m3_custom") && length(info$free) == 0L) {
      c(i = "A custom {.cls m3} knows its parameters only from their links: \
             build it with {.code m3(..., links = list(...))}, one link per \
             parameter of its activation formulas.")
    }
    cli::cli_abort(
      c(
        "{.arg pars} names {.val {unknown}}, which the model does not have.",
        i = "Its parameters are {.val {known}}.",
        hint
      ),
      call = call
    )
  }
  missing <- setdiff(info$free, names(pars))
  if (length(missing) > 0L) {
    # a missing default member could have been given as its alternative;
    # not said when `pars` chose a member and only missed one of its terms
    groups <- Filter(function(g) {
      any(names_alternative(g, missing)) &&
        !any(names_alternative(g, names(pars)))
    }, info$alternatives)
    alternative_hint <- vapply(groups, function(g) {
      paste0(
        "{.val ", g[[1L]], "} has the alternative",
        if (length(g) > 2L) "s " else " ",
        paste0("{.val ", g[-1L], "}", collapse = ", "),
        "; give exactly one of them."
      )
    }, character(1))
    cli::cli_abort(
      c(
        "{.arg pars} is missing {.val {missing}}.",
        i = "Every estimated parameter needs a value: {.val {info$free}}.",
        stats::setNames(alternative_hint, rep("i", length(alternative_hint)))
      ),
      call = call
    )
  }
  pars
}

#' Validate the between-subject SDs and fill the ones not given with 0
#' @noRd
check_sds <- function(sds, pars, model, call = rlang::caller_env()) {
  info <- model_parameters(model)
  out <- stats::setNames(rep(0, length(pars)), names(pars))
  if (is.null(sds)) {
    return(out)
  }
  if (!is.numeric(sds) || is.null(names(sds)) || anyNA(names(sds))) {
    cli::cli_abort(
      "{.arg sds} must be a named numeric vector of between-subject SDs \\
       on the link scale, or {.code NULL}.",
      call = call
    )
  }
  fixed <- intersect(names(sds), info$fixed)
  if (length(fixed) > 0L) {
    cli::cli_abort(
      "{.arg sds} names {.val {fixed}}, which the model fixes; a fixed \\
       parameter cannot vary between subjects.",
      call = call
    )
  }
  check_unchosen(names(sds), names(pars), model, "{.arg sds}", call = call)
  unknown <- setdiff(names(sds), names(pars))
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "{.arg sds} names {.val {unknown}}, which {.arg pars} does not give.",
      call = call
    )
  }
  negative <- names(sds)[is.na(sds) | sds < 0]
  if (length(negative) > 0L) {
    cli::cli_abort(
      "{.arg sds} must be non-negative; {.val {negative}} {?is/are} not.",
      call = call
    )
  }
  out[names(sds)] <- sds
  out
}

#' Validate subject values supplied instead of drawn
#'
#' Covariates, when there are any, must be supplied too: drawing them
#' afresh beside given subject values would break the correlation between
#' the two.
#'
#' @return A matrix, subjects by parameters then covariates, on the link
#'   scale.
#' @noRd
check_subject_pars <- function(subject_pars, pars, sds, n_subjects,
                               covariates = NULL,
                               call = rlang::caller_env()) {
  needed <- c("id", "term", "true_value")
  bad <- !is.data.frame(subject_pars) ||
    !all(needed %in% names(subject_pars))
  if (bad) {
    cli::cli_abort(
      "{.arg subject_pars} must be a data frame with the columns \\
       {.val {needed}}.",
      call = call
    )
  }
  ids <- as.character(seq_len(n_subjects))
  varying <- c(names(sds)[sds > 0], names(covariates))
  bad_id <- setdiff(unique(as.character(subject_pars$id)), ids)
  # a term outside `varying` would drive the data and be absent from the
  # subject truth, so it is refused rather than silently dropped
  bad_term <- setdiff(unique(subject_pars$term), varying)
  if (length(bad_id) > 0L || length(bad_term) > 0L) {
    cli::cli_abort(
      c(
        "{.arg subject_pars} does not match the design.",
        i = if (length(bad_id) > 0L) "Unknown id{?s}: {.val {bad_id}}.",
        i = if (length(bad_term) > 0L) {
          "Term{?s} {.val {bad_term}} {?does/do} not vary; only parameters \\
           with a positive {.arg sds} entry can take subject values."
        }
      ),
      call = call
    )
  }
  values <- matrix(
    c(pars, rep(NA_real_, length(covariates))),
    nrow = n_subjects, ncol = length(pars) + length(covariates), byrow = TRUE,
    dimnames = list(ids, c(names(pars), names(covariates)))
  )
  for (term in unique(subject_pars$term)) {
    rows <- subject_pars[subject_pars$term == term, , drop = FALSE]
    have <- as.character(rows$id)
    if (!setequal(have, ids) || anyDuplicated(have) > 0L) {
      cli::cli_abort(
        "{.arg subject_pars} must give {.val {term}} once for every \\
         subject 1 to {n_subjects}.",
        call = call
      )
    }
    values[have, term] <- rows$true_value
  }
  missing <- setdiff(varying, unique(subject_pars$term))
  if (length(missing) > 0L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    what <- if (all(missing %in% names(covariates))) {
      "covariate"
    } else {
      "varying term"
    }
    cli::cli_abort(
      "{.arg subject_pars} must give the {what}{?s} {.val {missing}}.",
      call = call
    )
  }
  values
}

#' One subject's parameters on the natural scale, fixed ones included
#' @noRd
natural_pars <- function(link_values, model) {
  info <- model_parameters(model)
  all_values <- as.list(link_values)
  for (p in setdiff(info$fixed, names(all_values))) {
    all_values[[p]] <- info$fixed_values[[p]]
  }
  lapply(stats::setNames(names(all_values), names(all_values)), function(p) {
    natural_value(all_values[[p]], info$links[[p]] %||% "identity")
  })
}

#' Check that the generator produced the model's response columns
#'
#' Only `resp_vars` are checked: `other_vars` mixes column names with
#' constants (`sdt_yn` carries `dist = "normal"`, measured), so it
#' cannot be read as a list of columns. bmm's own data checks, reached
#' through the mock backend in the tests, cover the rest.
#'
#' @noRd
check_generated <- function(data, model, covariate_names = NULL,
                            task_col = NULL, design = NULL, responses = TRUE,
                            call = rlang::caller_env()) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "The generator must return a data frame, \\
       not {.obj_type_friendly {data}}.",
      call = call
    )
  }
  if (!is.null(design)) {
    owned <- intersect(names(design), names(data))
    if (length(owned) > 0L) {
      cli::cli_abort(
        c(
          "The generator returned column{?s} {.val {owned}}, which \\
           {?is a column/are columns} of the trial design.",
          i = "The design columns are bound into the data as given; a \\
               generator returns the response columns only."
        ),
        call = call
      )
    }
    if (nrow(data) != nrow(design)) {
      cli::cli_abort(
        "The generator returned {nrow(data)} row{?s} for a trial design \\
         of {nrow(design)}.",
        call = call
      )
    }
  }
  clash <- intersect(covariate_names, names(data))
  if (length(clash) > 0L) {
    cli::cli_abort(
      "The generator returned column{?s} {.val {clash}}, which {?is/are} \\
       also {?a/} covariate name{?s}.",
      call = call
    )
  }
  if (!is.null(task_col) && task_col %in% names(data)) {
    cli::cli_abort(
      "The generator returned a column {.val {task_col}}, which is the \\
       task column; choose another {.arg task_col}.",
      call = call
    )
  }
  # bmm's frame is not checked for the model's `resp_vars`: they are not
  # always the columns bmm writes (the trial-row `mpt`, a count `sdt_cdp`)
  needed <- if (responses) model_response_columns(model)
  missing <- setdiff(needed, names(data))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "The generated data lack the model's column{?s} {.val {missing}}.",
        i = "The generator returned {.val {names(data)}}."
      ),
      call = call
    )
  }
  invisible(data)
}

# tasks ---------------------------------------------------------------------

# The one rule for a task column: it prefixes every task term (`kappa_task1`),
# so a reserved word, `_` or `.` would break the formula or the term split.
# ASCII only: make.names() alone accepts letters of the current locale, and a
# grid started under one locale must resume under another.
check_task_col <- function(task_col, allow_null = FALSE,
                           call = rlang::caller_env()) {
  if (allow_null && is.null(task_col)) {
    return(invisible(task_col))
  }
  single <- is.character(task_col) && length(task_col) == 1L &&
    !is.na(task_col)
  valid <- single && grepl("^[A-Za-z][A-Za-z0-9]*$", task_col) &&
    make.names(task_col) == task_col
  if (valid) {
    return(invisible(task_col))
  }
  found <- if (single) {
    "{.val {task_col}}"
  } else {
    "{.obj_type_friendly {task_col}}"
  }
  cli::cli_abort(
    c(
      paste0(
        "{.arg task_col} must be ",
        if (allow_null) "{.code NULL} or ",
        "a single syntactic name of ASCII letters and digits, without ",
        "{.code _} or {.code .}, not ", found, "."
      ),
      i = if (single) {
        'A reserved word such as {.val {c("if", "NA")}} is not accepted; \
         {.val {c("task", "cond2")}} are.'
      }
    ),
    call = call
  )
}

#' Validate `tasks` and, when there are tasks, `task_col`
#'
#' A task level becomes part of a brms coefficient name (`task1`) and so of
#' a term, which is why it may hold letters and digits only. A single level
#' is refused: brms would estimate one coefficient per parameter, which the
#' extraction reads back under the bare parameter name, so the truth terms
#' (`kappa_task1`) would never match.
#'
#' @return A list with `tasks` and `task_col`, both `NULL` without tasks.
#' @noRd
check_tasks <- function(tasks, task_col, model, covariates = NULL,
                        call = rlang::caller_env()) {
  if (is.null(tasks)) {
    return(list(tasks = NULL, task_col = NULL))
  }
  if (!is.character(tasks) || anyNA(tasks) || length(tasks) < 2L) {
    cli::cli_abort(
      "{.arg tasks} must be {.code NULL} or a character vector of at least \\
       two task levels, not {.obj_type_friendly {tasks}}.",
      call = call
    )
  }
  bad_level <- tasks[!grepl("^[A-Za-z0-9]+$", tasks)]
  if (length(bad_level) > 0L) {
    cli::cli_abort(
      "{.arg tasks} level{?s} {.val {bad_level}} must consist of letters \\
       and digits only.",
      call = call
    )
  }
  if (anyDuplicated(tasks) > 0L) {
    cli::cli_abort(
      "{.arg tasks} names {.val {unique(tasks[duplicated(tasks)])}} more \\
       than once.",
      call = call
    )
  }
  check_task_col(task_col, call = call)
  info <- model_parameters(model)
  # other_vars also holds constants (sdt_yn's dist = "normal"), so a name
  # equal to one is refused too; that is deliberate, as in
  # check_covariates(): it catches a clash with a real column such as
  # n_trials before any generator runs, at the price of a few odd names
  columns <- model_columns(model)
  taken <- c(
    "id", info$candidates, info$fixed, unlist(columns, use.names = FALSE),
    names(covariates)
  )
  if (task_col %in% taken) {
    cli::cli_abort(
      c(
        "{.arg task_col} {.val {task_col}} cannot be used.",
        i = "It must differ from {.val id}, the model's parameters and data \\
             columns, and the covariates."
      ),
      call = call
    )
  }
  list(tasks = tasks, task_col = task_col)
}

#' The full terms of parameters over tasks, parameter-major
#'
#' `c("kappa", "thetat")` over tasks 1 and 2 of `task` gives `kappa_task1`,
#' `kappa_task2`, `thetat_task1`, `thetat_task2`: brms's coefficient name
#' for `0 + task` after the parameter (D27). Without tasks, the parameters.
#'
#' @noRd
task_terms <- function(pars, tasks = NULL, task_col = NULL) {
  if (is.null(tasks) || length(pars) == 0L) {
    return(pars)
  }
  as.vector(t(outer(pars, paste0("_", task_col, tasks), paste0)))
}

#' Expand a `pars` or `sds` vector to full task terms
#'
#' A name is a free parameter, shared by every task, or a full term, which
#' overrides the shared value for its task. A fixed parameter stays bare
#' (in `sds` it is left for `check_sds()` to refuse). Free parameters come
#' out in the order they first appear, then any not named at all (so that
#' `check_pars()` can report them missing), each over the tasks in order;
#' a term with no value is left out.
#'
#' @return `x` unchanged without tasks or when it is not a named numeric
#'   vector (the checks after it report that); otherwise the expanded
#'   vector.
#' @noRd
expand_task_values <- function(x, model, tasks, task_col, arg,
                               call = rlang::caller_env()) {
  shaped <- is.numeric(x) && !is.null(names(x)) && !anyNA(names(x))
  if (is.null(tasks) || !shaped) {
    return(x)
  }
  given <- names(x)
  info <- model_parameters(model, given)
  # every member of an alternative group owns its terms, so that naming
  # the unchosen one, or both, reaches the check that says so
  per_task <- lapply(stats::setNames(nm = info$candidates), function(p) {
    task_terms(p, tasks, task_col)
  })
  owner <- rep(NA_character_, length(given))
  for (p in info$candidates) {
    owner[given == p | given %in% per_task[[p]]] <- p
  }
  unknown <- given[is.na(owner) & !given %in% info$fixed]
  if (length(unknown) > 0L) {
    example <- task_terms(info$free, tasks, task_col)[1L]
    cli::cli_abort(
      c(
        "{.arg {arg}} names {.val {unknown}}, which {?is/are} neither a \\
         parameter of the model nor one of its task terms.",
        i = paste0(
          "Name a free parameter for every task, or one task of it as ",
          "{.val ", example, "}; fixed parameters are not per task. ",
          "Tasks: {.val {tasks}}."
        )
      ),
      call = call
    )
  }

  out <- numeric()
  for (p in unique(c(owner[!is.na(owner)], info$free))) {
    for (term in per_task[[p]]) {
      if (term %in% given) {
        out[[term]] <- x[[term]]
      } else if (p %in% given) {
        out[[term]] <- x[[p]]
      }
    }
  }
  c(out, x[given %in% info$fixed])
}

#' Refuse bare parameter names in `cors` when there are tasks
#' @noRd
check_task_cors <- function(cors, model, tasks, task_col,
                            call = rlang::caller_env()) {
  if (is.null(tasks) || !is.matrix(cors)) {
    return(invisible(cors))
  }
  free <- model_parameters(model)$candidates
  bare <- intersect(unique(c(rownames(cors), colnames(cors))), free)
  if (length(bare) > 0L) {
    cli::cli_abort(
      c(
        "{.arg cors} names {.val {bare}}, but with tasks a correlation is \\
         between task terms.",
        i = "Use the full terms, such as \\
             {.val {task_terms(bare[[1L]], tasks, task_col)}}."
      ),
      call = call
    )
  }
  invisible(cors)
}

#' Which columns of the subject values each generator call reads
#'
#' One element per task (a single one without tasks): a character vector
#' of value columns named by the bare parameter the generator sees.
#'
#' @noRd
task_layout <- function(pars, model, tasks, task_col) {
  terms <- names(pars)
  if (is.null(tasks)) {
    return(list(stats::setNames(terms, terms)))
  }
  info <- model_parameters(model, terms)
  fixed <- terms[terms %in% info$fixed]
  lapply(tasks, function(task) {
    suffix <- paste0("_", task_col, task)
    own <- terms[terms %in% paste0(info$free, suffix)]
    bare <- substr(own, 1L, nchar(own) - nchar(suffix))
    stats::setNames(c(own, fixed), c(bare, fixed))
  })
}

# trial design ----------------------------------------------------------------

#' Validate `trial_design` (D52-D54) and bring a data frame to one shape
#'
#' A data frame without `id` is one trial list for every subject, and
#' needs `n_trials` rows. With `id`, it holds `n_trials` rows for each of
#' the subjects `1..n_subjects`. A function is checked per call, by
#' [trial_design_rows()]. `n_subjects = NULL` skips the check of the ids,
#' for a component, whose number of subjects is set later.
#'
#' @param where A prefix for every message, such as `"Grid row 2: "`.
#' @return `NULL`, the function, or a plain data frame without row names.
#' @noRd
check_trial_design <- function(trial_design, n_subjects, n_trials, model,
                               cov_names = NULL, task_col = NULL, where = "",
                               call = rlang::caller_env()) {
  if (is.null(trial_design) || is.function(trial_design)) {
    return(trial_design)
  }
  if (!is.data.frame(trial_design)) {
    cli::cli_abort(
      "{where}{.arg trial_design} must be {.code NULL}, a data frame or a \\
       function of {.arg n_trials}, not {.obj_type_friendly {trial_design}}.",
      call = call
    )
  }
  design <- as.data.frame(trial_design)
  rownames(design) <- NULL
  check_trial_design_columns(
    setdiff(names(design), "id"), model, cov_names, task_col, where,
    call = call
  )
  if (!"id" %in% names(design)) {
    check_trial_design_rows(nrow(design), n_trials, where, call = call)
    return(design)
  }
  ids <- as.character(design$id)
  if (!is.null(n_subjects)) {
    expected <- as.character(seq_len(n_subjects))
    if (!setequal(unique(ids), expected)) {
      cli::cli_abort(
        c(
          "{where}The {.val id} column of {.arg trial_design} must hold \\
           the subjects 1 to {n_subjects}, each once or more.",
          i = "It holds {.val {unique(ids)}}."
        ),
        call = call
      )
    }
  }
  for (id in unique(ids)) {
    check_trial_design_rows(
      sum(ids == id), n_trials, paste0(where, "For subject ", id, ", "),
      call = call
    )
  }
  design
}

#' A design's columns: at least one, and none the data already has
#'
#' `id`, the covariates, the task column and the model's response columns
#' are written by the engine or the generator; a design column of the same
#' name would be overwritten or would overwrite them.
#'
#' @noRd
check_trial_design_columns <- function(columns, model, cov_names = NULL,
                                       task_col = NULL, where = "",
                                       call = rlang::caller_env()) {
  if (length(columns) == 0L) {
    cli::cli_abort(
      "{where}{.arg trial_design} must have at least one column besides \\
       {.val id}.",
      call = call
    )
  }
  taken <- c(
    model_response_columns(model), cov_names, task_col
  )
  clash <- intersect(columns, taken)
  if (length(clash) > 0L) {
    cli::cli_abort(
      c(
        "{where}{cli::qty(clash)}{.arg trial_design} has the column{?s} \\
         {.val {clash}}, which the data already {?has/have}.",
        i = "A design column must differ from the model's response \\
             columns, the covariates and the task column."
      ),
      call = call
    )
  }
  invisible(columns)
}

#' @noRd
check_trial_design_rows <- function(n_rows, n_trials, where = "",
                                    verb = "has", call = rlang::caller_env()) {
  if (n_rows != n_trials) {
    cli::cli_abort(
      "{where}{.arg trial_design} {verb} {n_rows} row{?s}, but \\
       {.arg n_trials} is {n_trials}.",
      call = call
    )
  }
  invisible(n_rows)
}

#' Check that the generator can take a design, before anything is drawn
#'
#' A built-in adapter can when [trial_design_columns()] names columns for
#' the model, and then the design must have them (a function's result is
#' checked per call). A count adapter may take one and need not
#' ([count_design_columns()]); its counts are checked here when the design
#' is a data frame. A user generator can when it has a `trial_design`
#' formal or `...`.
#'
#' @noRd
check_trial_design_generator <- function(trial_design, generator, model,
                                         adapter = FALSE,
                                         call = rlang::caller_env()) {
  # the route: bmm reads whatever columns the model needs and names a
  # missing one itself
  if (adapter && is.na(adapter_name(model))) {
    return(invisible(NULL))
  }
  needed <- if (adapter) trial_design_columns(model) else character()
  optional <- if (adapter) count_design_columns(model) else character()
  if (length(optional) > 0L) {
    # a count model may also need a design: sdt_ranking with `m` a column
    if (length(needed) > 0L && is.null(trial_design)) {
      cli::cli_abort(
        c(
          "The built-in generator for {.cls {adapter_name(model)}} needs \\
           {.arg trial_design}.",
          i = "It reads the column{?s} {.val {c(needed, optional)}} per row."
        ),
        call = call
      )
    }
    if (is.data.frame(trial_design)) {
      check_trial_design_needs(
        names(trial_design), c(needed, optional),
        call = call
      )
      check_count_design(trial_design, model, call = call)
    }
    return(invisible(NULL))
  }
  if (adapter && length(needed) == 0L) {
    if (!is.null(trial_design)) {
      cli::cli_abort(
        c(
          "The built-in generator for {.cls {adapter_name(model)}} does not \\
           use a trial design.",
          i = "Leave {.arg trial_design} out, or supply a {.arg generator} \\
               that reads it."
        ),
        call = call
      )
    }
    return(invisible(NULL))
  }
  if (adapter) {
    if (is.null(trial_design)) {
      cli::cli_abort(
        c(
          "The built-in generator for {.cls {adapter_name(model)}} needs \\
           {.arg trial_design}.",
          i = "It reads the column{?s} {.val {needed}} per trial."
        ),
        call = call
      )
    }
    if (is.data.frame(trial_design)) {
      check_trial_design_needs(names(trial_design), needed, call = call)
    }
    return(invisible(NULL))
  }
  if (is.null(trial_design)) {
    return(invisible(NULL))
  }
  arguments <- names(formals(generator))
  if (!any(c("trial_design", "...") %in% arguments)) {
    cli::cli_abort(
      c(
        "{.arg generator} takes no {.arg trial_design} argument, so the \\
         trial design would not reach it.",
        i = "Add {.arg trial_design} as its fourth argument: \\
             {.code function(pars, n_trials, model, trial_design)}."
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' Every column a built-in adapter reads from a design it is given
#' @noRd
design_columns_read <- function(model) {
  c(trial_design_columns(model), count_design_columns(model))
}

#' @noRd
check_trial_design_needs <- function(columns, needed,
                                     call = rlang::caller_env()) {
  missing <- setdiff(needed, columns)
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg trial_design} lacks the column{?s} {.val {missing}}, which the \\
       built-in generator reads.",
      call = call
    )
  }
  invisible(columns)
}

#' Check the formula a generator is handed (D58)
#'
#' Only a built-in adapter that reads one gets it, and that adapter needs
#' it: its activations are checked here, before anything is drawn.
#'
#' @return The formula, or `NULL`.
#' @noRd
check_generator_formula <- function(formula, model, adapter,
                                    call = rlang::caller_env()) {
  reads <- adapter && adapter_reads_formula(model)
  if (is.null(formula)) {
    if (reads) m3_activations(NULL, model, call = call)
    return(NULL)
  }
  if (!inherits(formula, "bmmformula")) {
    cli::cli_abort(
      "{.arg formula} must be {.code NULL} or a {.cls bmmformula}, \
       not {.obj_type_friendly {formula}}.",
      call = call
    )
  }
  if (!adapter) {
    cli::cli_abort(
      c(
        "{.arg formula} reaches only a built-in generator, never \
         {.arg generator}.",
        i = "A generator you write closes over its own formula; leave \
             {.arg formula} out."
      ),
      call = call
    )
  }
  if (is.na(adapter_name(model))) {
    cli::cli_abort(
      c(
        "Generating through {.fn bmm::simulate_data} reads no formula.",
        i = "Leave {.arg formula} out."
      ),
      call = call
    )
  }
  if (!reads) {
    cli::cli_abort(
      c(
        "The built-in generator for {.cls {adapter_name(model)}} does not \
         read a formula.",
        i = "Only the custom {.cls m3} takes its activations from \
             {.arg formula}; leave it out."
      ),
      call = call
    )
  }
  m3_activations(formula, model, call = call)
  formula
}

#' One generator call's rows of the design
#'
#' The data frame itself; subject `i`'s rows of an `id`-keyed one, without
#' `id`; or a function's result for this call, checked as a data frame is.
#'
#' @noRd
trial_design_rows <- function(trial_design, i, n_trials, model, cov_names,
                              task_col, needed, call = rlang::caller_env()) {
  if (is.null(trial_design)) {
    return(NULL)
  }
  if (is.function(trial_design)) {
    rows <- trial_design(n_trials)
    if (!is.data.frame(rows)) {
      cli::cli_abort(
        "A {.arg trial_design} function must return a data frame, \\
         not {.obj_type_friendly {rows}}.",
        call = call
      )
    }
    if ("id" %in% names(rows)) {
      cli::cli_abort(
        c(
          "The {.arg trial_design} function returned a column {.val id}.",
          i = "It is called once per subject, so its rows are that \\
               subject's; give a data frame for an {.val id}-keyed design."
        ),
        call = call
      )
    }
    rows <- as.data.frame(rows)
    rownames(rows) <- NULL
    check_trial_design_columns(
      names(rows), model, cov_names, task_col,
      call = call
    )
    check_trial_design_rows(
      nrow(rows), n_trials,
      verb = "returned", call = call
    )
    check_trial_design_needs(names(rows), needed, call = call)
    if (length(needed) > 0L) check_count_design(rows, model, call = call)
    return(rows)
  }
  if (!"id" %in% names(trial_design)) {
    return(trial_design)
  }
  own <- as.character(trial_design$id) == as.character(i)
  rows <- trial_design[own, setdiff(names(trial_design), "id"), drop = FALSE]
  rownames(rows) <- NULL
  rows
}

#' Run the generator for every subject, and every task within a subject
#'
#' With a trial design, each call gets its rows as `trial_design` and the
#' same rows are bound into the data before the generator's columns.
#'
#' @return A list with `data` and `design_columns`, the columns the design
#'   contributed (`character()` without one).
#' @noRd
generate_data <- function(values, pars, model, generator, n_subjects,
                          n_trials, tasks, task_col, cov_names,
                          trial_design = NULL, needed = character(),
                          formula = NULL, call = rlang::caller_env()) {
  layout <- task_layout(pars, model, tasks, task_col)
  # bmm's `simulate_data()` takes the link scale and returns the design with
  # the responses added, so it gets neither a conversion nor a second bind
  route <- identical(generator, generate_simulate_data)
  design_columns <- NULL
  pieces <- lapply(seq_len(n_subjects), function(i) {
    lapply(seq_along(layout), function(k) {
      # keep the names when the matrix has a single column
      link_values <- stats::setNames(values[i, layout[[k]]], names(layout[[k]]))
      design <- trial_design_rows(
        trial_design, i, n_trials, model, cov_names, task_col, needed,
        call = call
      )
      pars_k <- if (route) {
        as.list(link_values)
      } else {
        natural_pars(link_values, model)
      }
      # the 0.2.0 call without a design or a formula; a formula reaches
      # only an adapter that reads one (D58)
      rows <- if (!is.null(formula)) {
        generator(pars_k, n_trials, model,
          trial_design = design,
          formula = formula
        )
      } else if (is.null(design)) {
        generator(pars_k, n_trials, model)
      } else {
        generator(pars_k, n_trials, model, trial_design = design)
      }
      check_generated(
        rows, model, cov_names, task_col, if (!route) design,
        responses = !route
      )
      rows <- tibble::as_tibble(rows)
      if (!is.null(design)) {
        if (is.null(design_columns)) {
          design_columns <<- names(design)
        } else if (!identical(names(design), design_columns)) {
          cli::cli_abort(
            "The {.arg trial_design} function returned the columns \\
             {.val {names(design)}} on one call and \\
             {.val {design_columns}} on another.",
            call = call
          )
        }
        if (!route) {
          rows <- dplyr::bind_cols(tibble::as_tibble(design), rows)
        }
      }
      if (!is.null(tasks)) {
        rows <- tibble::add_column(
          rows,
          !!task_col := factor(rep(tasks[[k]], nrow(rows)), levels = tasks),
          .before = 1L
        )
      }
      tibble::add_column(
        rows,
        id = factor(rep(i, nrow(rows)), levels = seq_len(n_subjects)),
        .before = 1L
      )
    })
  })
  list(
    data = dplyr::bind_rows(do.call(c, pieces)),
    design_columns = design_columns %||% character()
  )
}

#' Run an expression under a seed, or as is when there is none
#' @noRd
with_seed_if <- function(seed, expr) {
  if (is.null(seed)) {
    return(expr)
  }
  withr::with_seed(seed, expr)
}

#' The truth tables of a simulation, on the link scale
#' @noRd
truth_tables <- function(pars, sds, values, cors = NULL, covariates = NULL) {
  varying <- names(sds)[sds > 0]
  cov_names <- names(covariates)
  population <- tibble::tibble(
    term = names(pars),
    true_value = as.double(unname(pars))
  )
  subjects <- tibble::tibble(
    id = rep(rownames(values), times = length(varying)),
    term = rep(varying, each = nrow(values)),
    true_value = as.double(values[, varying, drop = TRUE])
  )
  empty <- tibble::tibble(
    id = character(), term = character(), true_value = double()
  )
  if (length(varying) == 0L) subjects <- empty
  covariate_rows <- empty
  if (length(cov_names) > 0L) {
    covariate_rows <- tibble::tibble(
      id = rep(rownames(values), times = length(cov_names)),
      term = rep(cov_names, each = nrow(values)),
      true_value = as.double(values[, cov_names, drop = TRUE])
    )
  }
  list(
    population = population,
    subjects = subjects,
    sd = sd_table(sds),
    cor = cor_table(cors),
    covariates = covariate_rows
  )
}

#' Simulate data from a bmm model with known parameters
#'
#' The generate half of the engine: a model plus population values on
#' the link scale become a data set and the truth that produced it, so
#' that [recover()] and [recover_subjects()] can score a fit of that
#' data. Subject values are drawn on the link scale around the
#' population values, converted to the natural scale through
#' [inverse_link()] (a `softmax` term excepted, see the details), and
#' handed to the model's own `r<model>()` generator,
#' or to the function you pass as `generator`, which always takes
#' precedence over the built-in one.
#'
#' @param model A `bmmodel`, built with the column names the fit will
#'   use, so the generated columns match.
#' @param pars Named numeric: population values **on the link scale
#'   under bmm's parameter names**, one per estimated parameter. A
#'   fixed parameter may be given too, in which case the generator uses
#'   that value. May also be a function with no arguments returning such
#'   a vector, evaluated under `seed`, for random hyperparameters.
#' @param n_subjects,n_trials Subjects, and trials per subject and per
#'   row of the generator's layout (for `sdt_yn`, per stimulus class).
#'   With a `trial_design`, `n_trials` is the number of design rows per
#'   subject, which for a count model are rows of data, not trials (see
#'   the section "Trial design").
#' @param sds Named numeric: between-subject standard deviations on the
#'   link scale. A parameter not named does not vary. `NULL` means no
#'   parameter varies. May be a function, as `pars`.
#' @param cors A correlation matrix between subject values on the link
#'   scale, with the parameter and covariate names as dimnames; terms it
#'   does not name are uncorrelated. `NULL` means none are correlated. May
#'   be a function, as `pars`. [cors_from_factors()] builds one from
#'   factor loadings.
#' @param covariates Observed, error-free person variables drawn jointly
#'   with the parameters: a named list of `c(mean = , sd = )`. Each
#'   becomes a subject-constant data column after `id`. A name must be
#'   syntactic, contain no `_`, and differ from the model's parameters and
#'   columns.
#' @param tasks `NULL`, or a character vector of at least two task levels
#'   (letters and digits) for a design in which every subject does every
#'   task. Each free parameter then has one value per task, under the term
#'   `<parameter>_<task_col><level>` (`kappa_task1`), brms's coefficient
#'   name for `0 + task`. See the details.
#' @param task_col The name of the task column in `data`, `"task"` by
#'   default. Used only with `tasks`. It must be a syntactic name of ASCII
#'   letters and digits, not a reserved word such as `"if"`.
#' @param coding What the task column means to a fit. `"cell"`, the
#'   default, leaves it as it was: a fit of `0 + task` estimates one value
#'   per task and the truth is those values. `"contrast"` attaches
#'   `contrasts` to the task column, so a fit of `1 + task` estimates an
#'   intercept and `length(tasks) - 1` contrasts, and `truth` holds those
#'   instead: `<parameter>` for the intercept and
#'   `<parameter>_<task_col><j>` for the contrasts, with the SD and
#'   correlation truths transformed with them.
#'
#'   **What is drawn does not change.** Subject values are drawn around
#'   the cell means exactly as under `"cell"`, from the same RNG stream, so
#'   `sds`, `cors` and `subject_pars` keep their meaning and a simulation
#'   is comparable across codings. Only the design the fit sees, and the
#'   truth it is scored against, differ.
#' @param contrasts The contrast matrix for `coding = "contrast"`:
#'   `length(tasks)` rows and one column fewer, or a function `(n)`
#'   returning one. [stats::contr.treatment] by default, so the intercept
#'   is the first task and each contrast a difference from it. For a study
#'   in which bmm's default prior should mean the same for every task, use
#'   an orthonormal coding such as `bayestestR::contr.equalprior`, whose
#'   intercept is the grand mean and whose contrasts are uncorrelated with
#'   it. Ignored under `coding = "cell"`.
#' @param subject_pars A data frame `id`, `term`, `true_value` (link
#'   scale) of subject values to use instead of drawing them, so that
#'   replications can share the same simulated people. With `covariates`
#'   it must give their values too.
#' @param formula `NULL`, or the `bmmformula` the model is fitted with,
#'   for a built-in generator that reads it: only the custom version of
#'   `m3`, whose activation formulas exist nowhere else (see the section
#'   "The m3 model"). A formula for any other model, or with a
#'   `generator`, is an error: a generator you write closes over its own.
#'   [recovery_grid()], [recovery_component()] and [sbc()] pass on the
#'   formula they fit with.
#' @param trial_design `NULL`, or the per-trial variables of the design
#'   (set sizes, non-target locations, option counts): what a generator
#'   needs per trial and the model reads from the data but does not hold.
#'   For a count model, the number of trials (and stimulus) of each row
#'   instead; see the section "Trial design".
#'   One of
#'   * a data frame of `n_trials` rows, one trial list used for every
#'     subject (and every task);
#'   * a data frame with an `id` column holding the subjects `1` to
#'     `n_subjects`, `n_trials` rows each, one trial list per subject;
#'   * a function `(n_trials)` returning a data frame of `n_trials` rows,
#'     called once per subject and task under `seed`, for designs drawn at
#'     random, such as non-target locations.
#'
#'   Each generator call receives its rows as `trial_design`, and the same
#'   rows are bound into `data` after `id`, the covariates and the task
#'   column. See the section "Trial design".
#' @param generator A function `(pars, n_trials, model)` returning one
#'   subject's rows as a data frame with the model's column names;
#'   `pars` is a named list on the natural scale, fixed parameters
#'   included, except a parameter whose link is `softmax`, which arrives
#'   on the link scale (see the details). With a `trial_design` it is
#'   called as `(pars, n_trials,
#'   model, trial_design)` and must have that fourth argument or `...`.
#'   `NULL` uses the adapter bmmtools ships for the model and, for a
#'   model without one, `bmm::simulate_data()` where the installed bmm
#'   exports it (see the details).
#' @param seed A seed applied with `withr::with_seed()` around the draws
#'   and the generator; `NULL` leaves the random number generator alone.
#'
#' @return A list of class `bmmtools_simulation` with `data` (a tibble,
#'   `id` first, then any covariates, then the task column), `truth` (a
#'   list of tibbles on the link scale: `population` with `term` and
#'   `true_value`; `subjects` with `id`, `term` and `true_value`; `sd` with
#'   `term` and `true_value`; `cor` with `term`, `var1`, `var2` and
#'   `true_value`;
#'   `covariates` with `id`, `term` and `true_value`), the realised
#'   `pars`, `sds`, `cors` (the full matrix over varying parameters then
#'   covariates, `NULL` with fewer than two) and `covariates`,
#'   `n_subjects`, `n_trials`, `seed` (`NA` when none), `model`,
#'   `generator` (`"user"`, `"adapter:<name>"` or `"bmm::simulate_data"`),
#'   `tasks` and `task_col` (both `NULL` without tasks),
#'   `trial_design` (`NULL`, the data frame, or a function's text),
#'   `trial_design_columns` (the columns it contributed to `data`) and
#'   `formula` (`NULL`, or the formula that reached the generator, each
#'   element deparsed to text).
#'
#' @details
#' Adapters exist for `sdt_yn`, `sdt_mafc`, `sdt_ranking`, `ezdm` (both
#' versions), `ddm`, `cswald` (both versions), `mixture2p`, `sdm`,
#' `mixture3p`, `imm` (`full`, `bsc` and `abc`) and `m3` (`ss`, `cs` and
#' `custom`). Every other model is simulated by `bmm::simulate_data()`
#' where the installed bmm exports it, among them `mpt`, `sdt_rating`,
#' `sdt_cdp`, `psychometric_function`, the other versions of the circular
#' models and the models fitted to one row per trial. The
#' function gets the subject's values on the link scale and `trial_design`
#' as its design, which holds whatever columns the model reads, and its
#' data are the rows returned with the responses added. Without it, such a
#' model takes a `generator`. The `mixture3p` and `imm`
#' adapters need a `trial_design`, and so does `sdt_ranking` when its `m`
#' names a column; see the section "Trial design". The custom `m3` needs
#' `formula`; see the section "The m3 model".
#' The four-parameter `ezdm` has RT summaries per boundary, so its model
#' names two columns in each of `mean_rt` and `var_rt`, upper boundary
#' first: `mean_rt = c(upper, lower)`, `var_rt = c(upper, lower)`. bmm's
#' constructor accepts one name each; the adapter refuses such a model
#' before any data are drawn. A boundary reached fewer than twice in a data
#' row leaves that boundary's mean and variance `NA`; bmm 1.4.1 keeps such
#' rows, fits that boundary through the response counts only, and warns
#' how many there are. For `sdt_ranking` with `dist = "normal"`, `pars`
#' takes `sdratio` on bmm's scale, the log of the ratio of signal to noise
#' SDs (0 for equal variances).
#' The truth for the subjects and for the SDs lists only the parameters
#' that vary, because a parameter that does not vary has nothing
#' person-level to recover.
#'
#' **Alternative parameterizations.** Where bmm offers two parameters for
#' one quantity and estimates only one of them (from bmm 1.4.1,
#' `criterion` and `bias` of `sdt_yn` and `sdt_rating`), `pars` names the
#' one to simulate and recover, and naming both is an error. The other
#' appears nowhere: not in `truth`, and not in `sds` or `cors`, which may
#' not name it. Without either, the error asks for bmm's default, the
#' first of the group. Fit with `recovery_formula(sim$model, pars =
#' sim$pars)`, which writes the same member.
#'
#' **Correlated draws.** Subject values and covariates are one
#' multivariate normal draw, `Z %*% chol(cors)`, over the varying
#' parameters in `pars` order and then the covariates, scaled by the SDs
#' afterwards. Without correlations this gives exactly the values an
#' uncorrelated draw gave in earlier versions, so seeded simulations
#' stay reproducible; adding a covariate never changes the parameter
#' values. A correlation pair is named `<a>__<b>`, the two names sorted
#' in the C locale.
#'
#' **Tasks.** With `tasks`, `pars` and `sds` may name a parameter, which
#' gives every task that value, or a full term such as `kappa_task2`, which
#' overrides it for that task; the realised `pars` and `sds` are stored
#' with full terms. `cors`, `subject_pars` and the truth tables use full
#' terms only, so a correlation between tasks is, for example,
#' `kappa_task1__kappa_task2`. The generator is called once per subject and
#' task with that task's values under the bare parameter names, and
#' `n_trials` is per task. The task values are cell means: fit them with
#' `recovery_formula(model, task_col = "task")`. Fixed parameters are the
#' same in every task. Adding tasks changes the random numbers drawn
#' compared with a simulation without them; `tasks = NULL` gives exactly
#' the simulation of earlier versions.
#'
#' @section Trial design:
#' A generator learns one subject's parameters and a number of trials. A
#' model whose responses depend on what was shown on each trial ---
#' `mixture3p` and `imm` need a set size and non-target locations --- gets
#' those through `trial_design`. The engine hands each generator call its
#' rows and binds the same rows into `data`, so the fit sees exactly the
#' trials the responses were drawn from; a generator returns the response
#' columns only, and returning a design column is an error. A design
#' column must differ from the model's response columns, the covariates
#' and the task column.
#'
#' **`mixture3p` and `imm`.** Their adapters read, from the columns the
#' model names: the set size, when `set_size` is a column name (a number
#' is every trial's set size); the non-target locations `nt_features`,
#' relative to the target, in radians; and for `imm` `full` and `bsc` the
#' distances `nt_distances`. A trial of set size `k` has its lures in the
#' first `k - 1` non-target columns, which must not be `NA`; columns
#' beyond are ignored and are `NA` by bmm's convention. Each trial is one
#' call of [bmm::rmixture3p()] or [bmm::rimm()], with the weights bmm's
#' likelihood gives that trial.
#'
#' **The `softmax` link.** `mixture3p`'s `thetat` and `thetant` are log
#' weights against a guessing weight of 0: on a trial with lures,
#' `(p_mem, p_nt, p_guess)` is the softmax of `(thetat, thetant, 0)`, the
#' lures sharing `p_nt` equally, and on a set-size-1 trial there is no
#' lure weight. Since no inverse of one term gives its natural value, a
#' parameter whose link is `softmax` reaches the generator on the link
#' scale, and [recover()] scores it there (its `scale` column says so).
#'
#' **`m3` with its numbers of options as columns.** When `num_options`
#' names columns, those columns are a trial design and each of its rows
#' is one trial: see the section "The m3 model".
#'
#' **Count models.** One row of `sdt_yn`, `sdt_mafc`, `sdt_ranking`,
#' `ezdm` or `m3` with numbers of options holds many trials. Without a
#' design, every row holds `n_trials` of them. A design is optional for
#' these models; with one, each design row is one row of `data` and
#' carries its own number of trials, so `n_trials` counts the design rows.
#' The trial count is read from the model's `n_trials` column, and for
#' `m3` and `sdt_ranking`, which have none, from a design column
#' `n_trials`. `sdt_ranking` whose `m` names a column reads each row's set
#' size from that column, so for it the design is required: a whole number
#' from 2 to the number of rank columns, with the ranks beyond it 0.
#' `sdt_yn` also reads its stimulus column
#' (0 or 1), so that 100 signal and 50 noise trials are
#' `data.frame(stimulus = c(1, 0), n_trials = c(100, 50))` under the
#' model's column names. A count must be a whole number of at least 1, and
#' of at least 3 for `ezdm`, whose generator refuses fewer; a design that
#' breaks this is refused before anything is drawn.
#'
#' Without `trial_design` nothing changes: the generator is called with
#' three arguments, as in bmmtools 0.2.0, and a seeded simulation gives
#' the same data, and so the same [fit_cached()] key. A data frame draws
#' no random numbers; a function draws its own, interleaved with the
#' generator's, once per subject and task. What a function returns can
#' only be checked once it has been called, so an error in it (wrong row
#' count, a missing column) stops the simulation after some random numbers
#' have been drawn; under `seed` that changes nothing, and without one the
#' random number stream has moved.
#'
#' @section The m3 model:
#' `m3`'s response is a count per category, in the columns `resp_cats`
#' names. With numbers of options on the model (`num_options = c(1, 4,
#' 5)`), a subject has **one row of `n_trials` trials** per task, drawn
#' with one [bmm::rm3()] call, as `sdt_mafc` has one row of counts. With
#' `num_options` naming columns, the options differ between trials, so
#' those columns come from `trial_design` and **each row is one trial**:
#' `n_trials` rows per subject, each counting one response in its
#' category. The probabilities are bmm's: each category's activation,
#' exponentiated under `choice_rule = "softmax"`, times its number of
#' options, normalised. The parameters' links are elementwise, and which
#' links the model has depends on the choice rule, so take `pars` on the
#' link scale of the model as built: `bmm::parameter_info()` lists them for
#' `ss` and `cs`, and the model's `links` for `custom`.
#'
#' The versions `ss` and `cs` take their activation formulas from bmm. The
#' `custom` version knows its activations only from the formula it is
#' fitted with, so it needs `formula`, holding one activation per category
#' (`corr ~ b + a + c`), and a model built with a link for each parameter
#' they use (`m3(..., links = list(c = "log", a = "log"))`); without links
#' bmm knows no parameter to give a value to until it fits. Every
#' parameter with a link must appear in an activation. Extra parameter
#' formulas in `formula` (`c ~ 1 + (1 | id)`) are ignored here, and a
#' grid records only the activations.
#'
#' @examples
#' \dontrun{
#' sim <- simulate_recovery(
#'   bmm::mixture2p(resp_error = "y"),
#'   pars = c(kappa = log(8), thetat = qlogis(0.75)),
#'   n_subjects = 30, n_trials = 60,
#'   sds = c(kappa = 0.3, thetat = 0.5), seed = 1
#' )
#' fit <- bmm::bmm(recovery_formula(sim$model), sim$data, sim$model)
#' recover(fit, sim$truth$population)
#' recover_subjects(fit, sim$truth$subjects)
#'
#' # two tasks, kappa lower in the second, correlated .6 across tasks
#' cors <- diag(2)
#' dimnames(cors) <- rep(list(c("kappa_task1", "kappa_task2")), 2)
#' cors[1, 2] <- cors[2, 1] <- 0.6
#' two_tasks <- simulate_recovery(
#'   bmm::mixture2p(resp_error = "y"),
#'   pars = c(kappa = log(8), kappa_task2 = log(5), thetat = qlogis(0.75)),
#'   n_subjects = 30, n_trials = 60,
#'   sds = c(kappa_task1 = 0.3, kappa_task2 = 0.3), cors = cors,
#'   tasks = c("1", "2"), seed = 1
#' )
#' formula <- recovery_formula(
#'   two_tasks$model,
#'   re_cor = "within", task_col = "task"
#' )
#'
#' # a per-trial design: a condition the generator reads on every trial
#' shifted <- function(pars, n_trials, model, trial_design) {
#'   mu <- ifelse(trial_design$cond == "a", 0, 0.5)
#'   data.frame(y = vapply(mu, function(m) {
#'     bmm::rmixture2p(1, mu = m, kappa = pars$kappa, p_mem = pars$thetat)
#'   }, numeric(1)))
#' }
#' sim <- simulate_recovery(
#'   bmm::mixture2p(resp_error = "y"),
#'   pars = c(kappa = log(8), thetat = qlogis(0.75)),
#'   n_subjects = 10, n_trials = 40,
#'   trial_design = function(n_trials) {
#'     data.frame(cond = sample(c("a", "b"), n_trials, replace = TRUE))
#'   },
#'   generator = shifted, seed = 1
#' )
#'
#' # mixture3p: set size 2 to 4, non-target locations drawn per trial
#' lures <- function(n_trials) {
#'   ss <- sample(2:4, n_trials, replace = TRUE)
#'   nt <- matrix(runif(3 * n_trials, -pi, pi), n_trials)
#'   nt[col(nt) >= ss] <- NA
#'   data.frame(ss = ss, nt1 = nt[, 1], nt2 = nt[, 2], nt3 = nt[, 3])
#' }
#' sim <- simulate_recovery(
#'   bmm::mixture3p(
#'     resp_error = "y", nt_features = paste0("nt", 1:3), set_size = "ss"
#'   ),
#'   pars = c(kappa = log(8), thetat = 1.5, thetant = 0),
#'   n_subjects = 10, n_trials = 60, trial_design = lures, seed = 1
#' )
#'
#' # a custom m3: the activation formulas reach the adapter through formula
#' model <- bmm::m3(
#'   resp_cats = c("corr", "other", "npl"), num_options = c(1, 4, 5),
#'   choice_rule = "simple", version = "custom",
#'   links = list(c = "log", a = "log")
#' )
#' formula <- bmm::bmf(
#'   corr ~ b + a + c, other ~ b + a, npl ~ b,
#'   c ~ 1 + (1 | id), a ~ 1 + (1 | id)
#' )
#' sim <- simulate_recovery(
#'   model,
#'   pars = c(c = log(3), a = log(0.5)),
#'   n_subjects = 30, n_trials = 100, sds = c(c = 0.3),
#'   formula = formula, seed = 1
#' )
#' }
#'
#' @export
simulate_recovery <- function(model,
                              pars,
                              n_subjects,
                              n_trials,
                              sds = NULL,
                              cors = NULL,
                              covariates = NULL,
                              tasks = NULL,
                              task_col = "task",
                              coding = c("cell", "contrast"),
                              contrasts = NULL,
                              subject_pars = NULL,
                              formula = NULL,
                              trial_design = NULL,
                              generator = NULL,
                              seed = NULL) {
  check_model(model)
  coding <- rlang::arg_match(coding)
  n_subjects <- check_count(n_subjects, "n_subjects")
  n_trials <- check_count(n_trials, "n_trials")
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L)) {
    cli::cli_abort("{.arg seed} must be a single number or {.code NULL}.")
  }

  generator_name <- "user"
  adapter <- is.null(generator)
  if (adapter) {
    generator <- default_generator(model)
    if (is.null(generator)) {
      abort_no_generator(model, call = rlang::current_env())
    }
    generator_name <- generator_label(model)
  }
  if (!is.function(generator)) {
    cli::cli_abort(
      "{.arg generator} must be a function, \\
       not {.obj_type_friendly {generator}}."
    )
  }

  covariates <- check_covariates(covariates, model)
  cov_names <- names(covariates)
  design <- check_tasks(tasks, task_col, model, covariates)
  tasks <- design$tasks
  task_col <- design$task_col
  if (identical(coding, "contrast")) {
    if (is.null(tasks)) {
      cli::cli_abort(c(
        "{.code coding = \"contrast\"} needs {.arg tasks}.",
        i = "A contrast is a comparison between tasks; without tasks there \\
             is nothing to contrast."
      ))
    }
    contrasts <- check_contrasts(contrasts, length(tasks))
  } else {
    contrasts <- NULL
  }
  trial_design <- check_trial_design(
    trial_design, n_subjects, n_trials, model, cov_names, task_col
  )
  check_trial_design_generator(trial_design, generator, model, adapter)
  formula <- check_generator_formula(formula, model, adapter)

  # functions first, under the seed and in a fixed order, so that random
  # hyperparameters continue the stream the subject draws then take
  out <- with_seed_if(seed, {
    truth <- resolve_simulation_truth(
      pars, sds, cors, model, tasks, task_col, covariates
    )
    pars <- truth$pars
    sds <- truth$sds
    cors <- truth$cors
    parts <- NULL
    values <- if (is.null(subject_pars)) {
      parts <- draw_parameter_values(pars, sds, cors, n_subjects)
      parts$values
    } else {
      check_subject_pars(subject_pars, pars, sds, n_subjects, covariates)
    }
    generated <- generate_data(
      values, pars, model, generator, n_subjects, n_trials,
      tasks, task_col, cov_names, trial_design,
      needed = if (adapter) design_columns_read(model) else character(),
      formula = formula
    )
    data <- generated$data
    # covariates are drawn after the generator, so their random numbers
    # never shift the ones that produced the responses
    if (!is.null(parts)) {
      values <- draw_covariate_values(parts, cors, covariates)
    }
    for (g in rev(cov_names)) {
      data <- tibble::add_column(
        data,
        !!g := unname(values[as.integer(data$id), g]),
        .after = "id"
      )
    }
    list(
      data = data, values = values,
      pars = pars, sds = sds, cors = cors,
      design_columns = generated$design_columns
    )
  })

  # the generating truth, always over the cells the data were drawn from
  cell_truth <- truth_tables(
    out$pars, out$sds, out$values, out$cors, covariates
  )
  truth <- cell_truth
  data <- out$data
  if (identical(coding, "contrast")) {
    # bind_rows() does not carry a factor's contrasts through, so the
    # matrix is attached to the finished column
    stats::contrasts(data[[task_col]]) <- contrasts
    effects <- contrast_truth(
      out$pars, out$sds, out$values, out$cors,
      contrasts = contrasts, tasks = tasks, task_col = task_col,
      covariates = covariates
    )
    truth <- truth_tables(
      effects$pars, effects$sds, effects$values, effects$cors, covariates
    )
    # one truth table per level, as `recover(level = )` reads it: the
    # intercepts are the parameter's population values and the contrasts
    # are its effects, scored apart from them
    is_effect <- truth$population$term %in% effects$effects
    truth <- c(
      truth[c("population", "subjects", "sd", "cor", "covariates")],
      list(effect = truth$population[is_effect, , drop = FALSE])
    )
    truth$population <- truth$population[!is_effect, , drop = FALSE]
  }

  structure(
    list(
      data = data,
      truth = truth,
      # what generated the data, which is what a later replication with
      # `subjects = "fixed"` must be given: the contrast truth is what the
      # fit is scored against, never what is drawn from
      cell_truth = if (identical(coding, "contrast")) cell_truth else NULL,
      coding = coding,
      contrasts = contrasts,
      pars = out$pars,
      sds = out$sds,
      cors = if (nrow(out$cors) < 2L) NULL else out$cors,
      covariates = covariates,
      n_subjects = n_subjects,
      n_trials = n_trials,
      seed = if (is.null(seed)) NA_real_ else as.double(seed),
      model = model,
      generator = generator_name,
      tasks = tasks,
      task_col = task_col,
      # a function is kept as its text, as cache_key() keeps `init`: its
      # environment would otherwise be saved into every cell file
      trial_design = function_key(trial_design),
      trial_design_columns = out$design_columns,
      # as in the cache key: the text, not the environment it was built in
      formula = if (!is.null(formula)) formula_key(formula)
    ),
    class = "bmmtools_simulation"
  )
}

# A function-valued truth is evaluated here, so under a seed this runs first
# inside it. The grid calls it the same way to know what a stored cell should
# hold.
resolve_simulation_truth <- function(pars, sds, cors, model, tasks, task_col,
                                     covariates, call = rlang::caller_env()) {
  pars <- resolve_truth_arg(pars, "pars", call = call)
  pars <- expand_task_values(pars, model, tasks, task_col, "pars", call = call)
  pars <- check_pars(pars, model, tasks, task_col, call = call)
  sds <- resolve_truth_arg(sds, "sds", call = call)
  sds <- expand_task_values(sds, model, tasks, task_col, "sds", call = call)
  sds <- check_sds(sds, pars, model, call = call)
  cors <- resolve_truth_arg(cors, "cors", want = "matrix", call = call)
  check_task_cors(cors, model, tasks, task_col, call = call)
  if (is.matrix(cors)) {
    check_unchosen(
      unique(c(rownames(cors), colnames(cors))), names(pars), model,
      "{.arg cors}",
      call = call
    )
  }
  cors <- check_cors(cors, pars, sds, covariates, call = call)
  list(pars = pars, sds = sds, cors = cors)
}

#' @export
print.bmmtools_simulation <- function(x, ...) {
  varying <- names(x$sds)[x$sds > 0]
  extra <- character()
  if (length(x$tasks) > 0L) {
    extra <- c(extra, paste0("; tasks: ", paste(x$tasks, collapse = ", ")))
  }
  if (length(x$covariates) > 0L) {
    extra <- c(extra, paste0(
      "; covariates: ", paste(names(x$covariates), collapse = ", ")
    ))
  }
  if (length(x$trial_design_columns) > 0L) {
    extra <- c(extra, paste0(
      "; trial design: ", paste(x$trial_design_columns, collapse = ", ")
    ))
  }
  activations <- intersect(
    names(x$formula), model_response_columns(x$model)
  )
  if (length(activations) > 0L) {
    extra <- c(extra, paste0(
      "; activation formulas: ", paste(activations, collapse = ", ")
    ))
  }
  nonzero <- x$truth$cor[x$truth$cor$true_value != 0, , drop = FALSE]
  if (!is.null(nonzero) && nrow(nonzero) > 0L) {
    extra <- c(extra, paste0(
      "; nonzero correlations: ",
      paste0(
        nonzero$term, " = ", signif(nonzero$true_value, 3),
        collapse = ", "
      )
    ))
  }
  cat(
    "<bmmtools_simulation> ", model_display_name(x$model), ": ",
    x$n_subjects, " subjects, ", x$n_trials, " trials, ",
    nrow(x$data), " rows; varying: ",
    if (length(varying) == 0L) "none" else paste(varying, collapse = ", "),
    extra,
    "\n",
    sep = ""
  )
  invisible(x)
}

#' The default recovery formula: every free parameter gets a random intercept
#'
#' The formula the validation scripts in bmm converged on:
#' `<parameter> ~ 1 + (1 | id)` for every parameter the model estimates,
#' and nothing for the ones it fixes. [recovery_grid()] uses it when no
#' formula is given; a user who wants to change one term can start
#' from it.
#'
#' @param model A `bmmodel`.
#' @param group The grouping variable, `"id"` by default.
#' @param re_cor Which random effects are correlated. `"none"` gives
#'   independent random effects: `(1 | id)`, or `(0 + task || id)` with
#'   tasks. `"within"` correlates the tasks of each parameter,
#'   `(0 + task | id)`, and needs `task_col`. `"all"` gives one correlation
#'   matrix across every parameter (and task), `(1 | p | id)` or
#'   `(0 + task | p | id)`, which is what the `model` estimator of
#'   correlation recovery reads.
#' @param task_col `NULL`, or the task column of a simulation with `tasks`
#'   (see [simulate_recovery()]). Each free parameter then gets one
#'   population value per task, `<parameter> ~ 0 + task`, and one
#'   subject-level effect per task: cell means, whose terms match the truth
#'   of the simulation.
#' @param coding How the tasks enter the formula. `"cell"`, the default,
#'   is cell means, `<parameter> ~ 0 + task`: one population value per
#'   task. `"contrast"` writes `<parameter> ~ 1 + task` instead, an
#'   intercept and a contrast per task beyond the first, which is what a
#'   study of *effects* wants. It needs `task_col`. The contrast matrix
#'   itself is carried by the data, not by the formula: give it to
#'   [simulate_recovery()] or [recovery_grid()] as `contrasts`, which
#'   attaches it to the task column so brms builds the matching design.
#' @param pars `NULL`, or the population values the data were simulated
#'   with, usually a simulation's `pars`. Only the names are read: they
#'   choose which member of an alternative parameterization the formula
#'   estimates (see the section below). `NULL` writes bmm's default member.
#'
#' @section Alternative parameterizations:
#' Some bmm models offer two parameters for one quantity and estimate
#' only one of them: from bmm 1.4.1, `sdt_yn()` and `sdt_rating()` have
#' `criterion` (measured from the noise mean) and `bias` (measured from
#' the midpoint between the noise and signal means). The formula writes
#' the member `pars` names, and bmm's default, the first of the group,
#' when `pars` is `NULL` or names neither. Naming both is an error, as it
#' is in bmm. [simulate_recovery()] and [recovery_grid()] choose the
#' member the same way, so `recovery_formula(sim$model, pars = sim$pars)`
#' fits what `sim` simulated.
#'
#' @return A `bmmformula`.
#'
#' @examples
#' \dontrun{
#' recovery_formula(bmm::mixture2p(resp_error = "y"))
#' recovery_formula(bmm::mixture2p(resp_error = "y"), re_cor = "all")
#' recovery_formula(
#'   bmm::mixture2p(resp_error = "y"),
#'   re_cor = "within", task_col = "task"
#' )
#' }
#'
#' @export
recovery_formula <- function(model,
                             group = "id",
                             re_cor = c("none", "within", "all"),
                             task_col = NULL,
                             coding = c("cell", "contrast"),
                             pars = NULL) {
  check_model(model)
  if (!is.null(pars) && (is.null(names(pars)) || anyNA(names(pars)))) {
    cli::cli_abort(
      "{.arg pars} must be {.code NULL} or a named vector, such as the \
       {.code pars} of a simulation; only its names are read."
    )
  }
  check_alternatives(model, names(pars), "pars")
  re_cor <- rlang::arg_match(re_cor)
  coding <- rlang::arg_match(coding)
  check_task_col(task_col, allow_null = TRUE)
  if (identical(coding, "contrast") && is.null(task_col)) {
    cli::cli_abort(c(
      "{.code coding = \"contrast\"} needs {.arg task_col}.",
      i = "A contrast is a comparison between tasks; without tasks there \\
           is nothing to contrast."
    ))
  }
  rlang::check_installed("bmm", "to build a bmm formula.")
  free <- model_parameters(model, names(pars))$free
  if (identical(re_cor, "within") && is.null(task_col)) {
    cli::cli_inform(
      "Without {.arg task_col} each parameter has a single random intercept, \\
       so there is nothing to correlate within a parameter; using \\
       {.code re_cor = \"none\"}."
    )
    re_cor <- "none"
  }
  if (identical(re_cor, "all") && length(free) < 2L) {
    if (is.null(task_col)) {
      cli::cli_inform(
        "The model estimates only one parameter, so there is nothing to \\
         correlate; using {.code re_cor = \"none\"}."
      )
      re_cor <- "none"
    } else {
      cli::cli_inform(
        "The model estimates only one parameter, so correlating across \\
         parameters is correlating its tasks; using \\
         {.code re_cor = \"within\"}."
      )
      re_cor <- "within"
    }
  }
  effects <- if (is.null(task_col)) {
    "1"
  } else if (identical(coding, "contrast")) {
    paste0("1 + ", task_col)
  } else {
    paste0("0 + ", task_col)
  }
  bar <- switch(re_cor,
    none = if (is.null(task_col)) " | " else " || ",
    within = " | ",
    all = " | p | "
  )
  formulas <- lapply(free, function(p) {
    stats::as.formula(
      paste0(p, " ~ ", effects, " + (", effects, bar, group, ")"),
      env = globalenv()
    )
  })
  do.call(bmm::bmf, formulas)
}
