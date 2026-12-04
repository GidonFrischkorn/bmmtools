# Parameter recovery: score fits against the values that generated the
# data.
#
# Both entry points work on the estimates tibble, so a fit is one
# accepted input among several rather than a requirement. That is what
# makes the score layer testable and installable with no fitting package
# present.

#' Turn whatever was passed as `fits` into an estimates tibble
#'
#' A fit, a list of fits (one per replication), or an estimates tibble
#' that has been extracted already.
#'
#' @noRd
as_estimates_input <- function(fits, level, group, ci_level, drop_constants,
                               call = rlang::caller_env()) {
  if (inherits(fits, "brmsfit")) {
    out <- extract_estimates(
      fits,
      level = level, group = group,
      ci_level = ci_level, drop_constants = drop_constants
    )
    out$replication <- 1L
    return(out)
  }

  is_fit_list <- is.list(fits) && !is.data.frame(fits) &&
    length(fits) > 0L &&
    all(vapply(fits, inherits, logical(1), what = "brmsfit"))
  if (is_fit_list) {
    labels <- names(fits)
    if (is.null(labels)) labels <- seq_along(fits)
    pieces <- lapply(seq_along(fits), function(i) {
      out <- extract_estimates(
        fits[[i]],
        level = level, group = group,
        ci_level = ci_level, drop_constants = drop_constants
      )
      out$replication <- labels[[i]]
      out
    })
    return(dplyr::bind_rows(pieces))
  }

  if (is.data.frame(fits)) {
    missing <- setdiff(estimates_required_columns(), names(fits))
    if (length(missing) > 0L) {
      cli::cli_abort(
        c(
          "{.arg fits} is missing the estimates column{?s} {.val {missing}}.",
          i = "An estimates tibble comes from {.fn extract_estimates}."
        ),
        call = call
      )
    }
    out <- tibble::as_tibble(fits)
    if (!"replication" %in% names(out)) out$replication <- 1L
    # a hand-built tibble carries no verdict; an unknown is not a failure
    if (!"converged" %in% names(out)) out$converged <- NA
    # a tibble that does not say which estimator produced it is a
    # posterior (milestone 8, decision 35). NA is filled too, not only a
    # missing column: binding a labelled tibble to an unlabelled one
    # leaves NA, and an NA estimator would become its own summary group.
    out$estimator <- fill_estimator(out)
    return(out)
  }

  cli::cli_abort(
    c(
      "{.arg fits} must be a {.cls brmsfit}, a list of them, or an \\
       estimates tibble, not {.obj_type_friendly {fits}}.",
      i = "An estimates tibble comes from {.fn extract_estimates}."
    ),
    call = call
  )
}

#' Check that the truth tibble carries what the join needs
#' @noRd
check_truth <- function(truth, keys, call = rlang::caller_env()) {
  check_truth_frame(truth, call = call)
  required <- c(keys, "true_value")
  missing <- setdiff(required, names(truth))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg truth} is missing the column{?s} {.val {missing}}.",
      call = call
    )
  }
  invisible(truth)
}

#' Decide which link belongs to each term, and on which scale to score
#'
#' A `bmmfit` carries its own link table, so scoring on the natural scale
#' needs no argument. A bare `brmsfit` or a bare estimates tibble carries
#' none, and rather than guess an identity link and report numbers on an
#' unstated scale, scoring falls back to the link scale and says so.
#'
#' @noRd
resolve_links <- function(fits, links, scale, call = rlang::caller_env()) {
  if (identical(scale, "link")) {
    return(list(links = NULL, scale = "link"))
  }

  if (!is.null(links)) {
    if (is.list(links)) links <- unlist(links)
    named_character <- is.character(links) &&
      !is.null(names(links)) &&
      !anyNA(names(links)) &&
      all(nzchar(names_or_empty(links)))
    if (!named_character) {
      cli::cli_abort(
        "{.arg links} must be a named character vector mapping a term \\
         to a link name.",
        call = call
      )
    }
    return(list(links = links, scale = "natural"))
  }

  model_links <- model_links_of(fits)
  if (!is.null(model_links)) {
    return(list(links = model_links, scale = "natural"))
  }

  cli::cli_inform(c(
    "No link information available, so scoring on the link scale.",
    i = "Supply {.arg links}, or pass a {.cls bmmfit}, to score on the \\
         natural scale."
  ))
  list(links = NULL, scale = "link")
}

#' @noRd
names_or_empty <- function(x) {
  nms <- names(x)
  if (is.null(nms)) character(0) else nms
}

#' The link table a bmm fit carries, if there is one
#'
#' That of the model the fit carries, read as any model is
#' ([model_links()]), so that the names are those of the fit's own draws.
#' A fit that carries no model has no table, and scoring then stays on
#' the link scale.
#' @noRd
model_links_of <- function(fits) {
  fit <- fits
  is_fit_list <- is.list(fits) && !is.data.frame(fits) &&
    length(fits) > 0L && inherits(fits[[1L]], "brmsfit")
  if (is_fit_list) {
    fit <- fits[[1L]]
  }
  if (!inherits(fit, "brmsfit")) {
    return(NULL)
  }
  model <- fit$bmm$model
  if (is.null(model)) {
    return(NULL)
  }
  links <- model_links(model)
  if (length(links) == 0L) {
    return(NULL)
  }
  unlist(links)
}

#' Join estimates to truth, warning about what did not match
#'
#' A generating value with no estimate is a warning that lists what was
#' available, ported from `check_recovery()`; an estimate with no
#' generating value is dropped in silence, because fits routinely
#' estimate more than a grid varies. Every generating value unmatched is
#' an error, because it almost always means a naming mismatch and a
#' zero-row result would hide it until a plot came out blank.
#'
#' `cross_check()` joins its reference the same way, so `values`, `arg`
#' and `hint` carry the other side's column names and vocabulary. The
#' defaults are `recover()`'s, so its behaviour is unchanged.
#'
#' @param values The columns of `truth` the join carries over.
#' @param arg The name this side goes by in the messages.
#' @param hint The closing line of the nothing-matched error.
#' @noRd
join_truth <- function(estimates, truth, keys,
                       values = "true_value",
                       arg = "truth",
                       hint = "Generating values use bmm's parameter names.",
                       call = rlang::caller_env()) {
  truth <- tibble::as_tibble(truth)[unique(c(keys, values))]

  unmatched <- dplyr::anti_join(
    dplyr::distinct(truth[keys]), estimates[keys],
    by = keys
  )
  joined <- dplyr::inner_join(
    estimates, truth,
    by = keys, relationship = "many-to-one"
  )

  if (nrow(joined) == 0L) {
    cli::cli_abort(
      c(
        "No term in {.arg {arg}} matches an estimated parameter.",
        i = "Estimated: {.val {unique(estimates$term)}}.",
        i = "In {.arg {arg}}: {.val {unique(truth$term)}}.",
        i = hint
      ),
      call = call
    )
  }

  if (nrow(unmatched) > 0L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    labels <- if ("id" %in% keys) {
      paste0(unmatched$term, " (id ", unmatched$id, ")")
    } else {
      unmatched$term
    }
    cli::cli_warn(c(
      "{nrow(unmatched)} row{?s} of {.arg {arg}} had no matching \\
       estimate and {?was/were} dropped.",
      x = "Not found: {.val {labels}}.",
      i = "Estimated: {.val {unique(estimates$term)}}."
    ))
  }

  joined
}

#' Put estimates, the interval bounds and truth on the natural scale
#'
#' All of them go through the same inverse link, so that both sides of the
#' comparison are on one scale and `bias` and `covered` are computed after
#' the transform rather than before it.
#'
#' `values` names the point columns to transform; the interval bounds are
#' always transformed, the 95 % pair and, when the table has it, the 50 %
#' pair. `cross_check()` passes `"estimate"` alone, because its reference
#' arrives on the comparison scale already and must not be transformed a
#' second time.
#'
#' The bounds are reordered afterwards. Two links in the vocabulary are
#' decreasing (`inverse` and `loglog`), so the transform of the lower
#' bound is the upper bound of the transformed interval; leaving them
#' swapped would make every interval empty and coverage zero.
#'
#' Two links are not monotone across zero, and an interval that spans
#' zero on the link scale needs more than a reorder. Under `sqrt` the
#' natural value is `x^2`, whose minimum, 0, lies inside such an
#' interval, so the image is `[0, max(low^2, high^2)]`. Under `inverse`
#' the natural value `1 / x` diverges inside it, so the image is not an
#' interval at all: the bounds become `NA`, coverage becomes `NA`, and a
#' warning names the terms, because a plausible-looking wrong interval
#' would silently deflate coverage.
#'
#' @noRd
to_natural_scale <- function(x, links, values = c("estimate", "true_value"),
                             call = rlang::caller_env()) {
  bounds <- list(c("ci_low", "ci_high"), inner_interval_columns())
  bounds <- Filter(function(pair) all(pair %in% names(x)), bounds)
  unbounded <- character()
  for (term in unique(x$term)) {
    link <- link_of(term, links)
    if (link %in% joint_links()) {
      # D56: no elementwise inverse, so the term stays on the link scale
      next
    }
    rows <- x$term == term
    for (pair in bounds) {
      low <- x[[pair[[1L]]]][rows]
      high <- x[[pair[[2L]]]][rows]
      image <- natural_interval(low, high, link)
      x[[pair[[1L]]]][rows] <- image$low
      x[[pair[[2L]]]][rows] <- image$high
      if (image$unbounded) unbounded <- union(unbounded, term)
    }
    for (value in values) {
      x[[value]][rows] <- inverse_link(x[[value]][rows], link)
    }
  }
  if (length(unbounded) > 0L) {
    cli::cli_warn(
      c(
        "Interval{?s} for {.val {unbounded}} span{?s/} zero on the link \\
         scale under the {.val inverse} link, so the natural-scale image \\
         is not an interval.",
        i = "Their bounds and {.field covered} are {.code NA}; score these \\
             terms with {.code scale = \"link\"}."
      ),
      call = call
    )
  }
  x
}

#' The natural-scale image of link-scale intervals under one link
#'
#' @return A list: `low`, `high`, and `unbounded`, whether any interval
#'   spanned zero under the `inverse` link and was set to `NA`.
#' @noRd
natural_interval <- function(ci_low, ci_high, link) {
  spans_zero <- ci_low < 0 & ci_high > 0
  # a row with no interval --- a failed ML fit keeps its row with
  # estimate and bounds NA (decision 40) --- neither spans zero nor
  # does not. Left NA it would both index NA rows here and make
  # `any()` return NA, which `if ()` refuses.
  spans_zero[is.na(spans_zero)] <- FALSE
  low <- inverse_link(ci_low, link)
  high <- inverse_link(ci_high, link)
  if (identical(link, "sqrt") && any(spans_zero)) {
    high[spans_zero] <- pmax(low, high)[spans_zero]
    low[spans_zero] <- 0
  }
  unbounded <- identical(link, "inverse") && any(spans_zero)
  if (unbounded) {
    low[spans_zero] <- NA_real_
    high[spans_zero] <- NA_real_
  }
  list(low = pmin(low, high), high = pmax(low, high), unbounded = unbounded)
}

#' Score the estimates of one level against its truth
#'
#' `sd` and `effect` rows are kept on the link scale whatever
#' `resolved$scale` says, because neither the SD of a link-scale random
#' effect nor a contrast between link-scale values has a natural-scale
#' counterpart that one inverse link would give: a difference of two
#' values is not the difference of their inverse links.
#'
#' A term whose link is joint (`softmax`, D56) stays on the link scale
#' too, and its rows' `scale` says so.
#'
#' `z` and `contraction` are computed before any transform, from the
#' link-scale moments and truth (Milestone 22, D60).
#'
#' @noRd
score_level <- function(estimates, truth, level, resolved, error_call,
                        prior_sd = NULL) {
  estimates <- estimates[estimates$level == level, , drop = FALSE]
  keys <- level_keys(level)
  if ("replication" %in% names(truth)) keys <- c(keys, "replication")
  if ("condition" %in% names(truth)) keys <- c(keys, "condition")

  joined <- join_truth(estimates, truth, keys, call = error_call)
  # the truth is still on the link scale here, as the moments are (D60)
  joined$z <- posterior_z(
    joined$post_mean_link, joined$post_sd_link, joined$true_value
  )
  joined$contraction <- row_contraction(joined, level, prior_sd)

  scale <- if (level %in% c("sd", "effect")) "link" else resolved$scale
  if (identical(scale, "natural")) {
    joined <- to_natural_scale(joined, resolved$links)
  }

  joined$bias <- joined$estimate - joined$true_value
  joined$covered <- joined$true_value >= joined$ci_low &
    joined$true_value <= joined$ci_high
  joined$covered_50 <- joined$true_value >= joined$ci_low_50 &
    joined$true_value <= joined$ci_high_50
  joined$scale <- rep(scale, nrow(joined))
  if (identical(scale, "natural")) {
    joint <- joint_link_terms(joined$term, resolved$links)
    joined$scale[joined$term %in% joint] <- "link"
  }
  joined
}

#' The posterior z-score of each row (Milestone 22, D59, D90)
#'
#' `(mean - truth) / sd` on the link scale. A zero or missing SD gives
#' `NA`: a constant has no spread to standardise by, and `Inf` would
#' poison every mean taken over it.
#'
#' @noRd
posterior_z <- function(mean, sd, truth) {
  ok <- !is.na(sd) & sd > 0
  out <- rep(NA_real_, length(mean))
  out[ok] <- (mean[ok] - truth[ok]) / sd[ok]
  out
}

#' The contraction of each row against its prior SD (D61, D63, D64, D90)
#'
#' `1 - post_sd_link^2 / prior_sd_link^2`, matched on `term` and `level`,
#' and on `condition` when the prior table has one. `NA` for subject rows
#' (D63: a subject posterior narrows through pooling as well as its own
#' data), for ML rows (D64: no prior), where no prior SD matches, and
#' where the prior SD is zero, missing or infinite. Not clamped at 0: a
#' posterior wider than its prior is a finding.
#'
#' @noRd
row_contraction <- function(joined, level, prior_sd) {
  out <- rep(NA_real_, nrow(joined))
  if (is.null(prior_sd) || identical(level, "subject") || nrow(joined) == 0L) {
    return(out)
  }
  prior <- match_prior_sd(joined, level, prior_sd)
  ok <- !is.na(prior) & is.finite(prior) & prior > 0 &
    !fill_estimator(joined) %in% "ml"
  out[ok] <- 1 - joined$post_sd_link[ok]^2 / prior[ok]^2
  out
}

#' The prior SD of each row, `NA` where the table has none
#' @noRd
match_prior_sd <- function(joined, level, prior_sd) {
  by_condition <- "condition" %in% names(prior_sd) &&
    "condition" %in% names(joined)
  key <- function(term, lv, condition) {
    if (by_condition) {
      paste(term, lv, condition, sep = "\r")
    } else {
      paste(term, lv, sep = "\r")
    }
  }
  table_key <- key(prior_sd$term, prior_sd$level, prior_sd$condition)
  row_key <- key(joined$term, rep(level, nrow(joined)), joined$condition)
  prior_sd$prior_sd_link[match(row_key, table_key)]
}

#' Turn `prior_sd` into a table of `term`, `level`, `prior_sd_link`
#'
#' `NULL` stays `NULL`. A data frame must have the three columns, and may
#' have `condition` (a grid's row label) as well. A prior check is read
#' through its cached fit, and a fit through [extract_estimates()], so its
#' terms match the posterior's by construction (D87). A brmsfit must have
#' sampled the prior alone: a posterior passed by mistake would give a
#' contraction near 0 and nothing would say why.
#'
#' The prior check's test comes first because it is a data frame too.
#'
#' @noRd
resolve_prior_sd <- function(prior_sd, level, call = rlang::caller_env()) {
  if (is.null(prior_sd)) {
    return(NULL)
  }
  if (inherits(prior_sd, "bmmtools_prior_check")) {
    return(prior_sd_from_fit(prior_check_fit(prior_sd, call), level))
  }
  if (is.data.frame(prior_sd)) {
    return(check_prior_sd_table(prior_sd, call = call))
  }
  if (inherits(prior_sd, "brmsfit")) {
    mode <- attr(prior_sd$prior, "sample_prior")
    if (!identical(mode, "only")) {
      mode <- if (is.null(mode)) "unknown" else as.character(mode)[[1L]]
      cli::cli_abort(
        c(
          "A fit given as {.arg prior_sd} must have sampled the prior \\
           alone.",
          x = "This one has {.arg sample_prior} {.val {mode}}.",
          i = "Refit with {.code sample_prior = \"only\"}, or use \\
               {.fn prior_check}, whose fits do."
        ),
        call = call
      )
    }
    return(prior_sd_from_fit(prior_sd, level))
  }
  cli::cli_abort(
    c(
      "{.arg prior_sd} must be a data frame of prior SDs, a fit with \\
       {.code sample_prior = \"only\"}, or a {.cls bmmtools_prior_check}, \\
       not {.obj_type_friendly {prior_sd}}.",
      i = "{.fn prior_sd_table} gives the table from a fit's priors."
    ),
    call = call
  )
}

#' The prior SDs of a prior-only fit, read as the posterior's are
#'
#' Subject rows are not asked for: their contraction is `NA` (D63).
#'
#' @noRd
prior_sd_from_fit <- function(fit, level) {
  level <- intersect(level, c("population", "effect", "sd"))
  if (length(level) == 0L) {
    return(NULL)
  }
  estimates <- extract_estimates(fit, level = level)
  sd <- estimates$post_sd_link
  if (is.null(sd)) sd <- rep(NA_real_, nrow(estimates))
  tibble::tibble(
    term = as.character(estimates$term),
    level = as.character(estimates$level),
    prior_sd_link = as.double(sd)
  )
}

#' The cached prior-only fit of a one-set prior check
#' @noRd
prior_check_fit <- function(x, call = rlang::caller_env()) {
  files <- attr(x, "files")
  # nolint next: object_usage_linter. Used by cli's glue interpolation.
  sets <- names(files) %||% attr(x, "sets")
  if (length(files) != 1L) {
    cli::cli_abort(
      c(
        "A prior check given as {.arg prior_sd} must hold one prior set.",
        x = "This one holds {length(files)}: {.val {sets}}.",
        i = "Run {.fn prior_check} on the set the fits used."
      ),
      call = call
    )
  }
  path <- cache_paths(files[[1L]])$rds
  if (!file.exists(path)) {
    cli::cli_abort(
      c(
        "The prior check's fit is not at {.path {path}}.",
        i = "Without {.arg file}, {.fn prior_check} keeps its fit in a \\
             temporary file that ends with the session; give it \\
             {.arg file} to keep the fit."
      ),
      call = call
    )
  }
  readRDS(path)
}

#' @noRd
check_prior_sd_table <- function(x, call = rlang::caller_env()) {
  needed <- c("term", "level", "prior_sd_link")
  missing <- setdiff(needed, names(x))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "A {.arg prior_sd} table needs the column{?s} {.val {missing}}.",
        i = "It has {.val {names(x)}}."
      ),
      call = call
    )
  }
  if (!is.numeric(x$prior_sd_link)) {
    cli::cli_abort(
      "Column {.val prior_sd_link} of {.arg prior_sd} must be numeric, \\
       not {.obj_type_friendly {x$prior_sd_link}}.",
      call = call
    )
  }
  out <- tibble::tibble(
    term = as.character(x$term),
    level = as.character(x$level),
    prior_sd_link = as.double(x$prior_sd_link)
  )
  if ("condition" %in% names(x)) out$condition <- as.character(x$condition)
  key <- do.call(paste, c(as.list(out[setdiff(names(out), "prior_sd_link")]),
    sep = "\r"
  ))
  if (anyDuplicated(key) > 0L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    twice <- unique(out$term[duplicated(key)])
    cli::cli_abort(
      c(
        "{.arg prior_sd} gives a prior SD for {.val {twice}} more than \\
         once.",
        i = "Give one row per term and level, or add a {.val condition} \\
             column to tell rows apart."
      ),
      call = call
    )
  }
  out
}

#' Say once which rows that could have a contraction had no prior SD
#' @noRd
inform_missing_prior_sd <- function(joined, prior_sd) {
  if (is.null(prior_sd)) {
    return(invisible(NULL))
  }
  could <- joined$level %in% c("population", "effect", "sd") &
    !fill_estimator(joined) %in% "ml"
  missing <- could & is.na(match_prior_sd_any(joined, prior_sd))
  if (!any(missing)) {
    return(invisible(NULL))
  }
  # nolint next: object_usage_linter. Used by cli's glue interpolation.
  what <- unique(paste0(joined$term[missing], " (", joined$level[missing], ")"))
  cli::cli_inform(c(
    "No prior SD for {.val {what}}; {cli::qty(length(what))}{?its/their} \\
     contraction is {.val {NA}}."
  ))
  invisible(NULL)
}

#' `match_prior_sd()` over rows of several levels
#' @noRd
match_prior_sd_any <- function(joined, prior_sd) {
  out <- rep(NA_real_, nrow(joined))
  for (lv in unique(joined$level)) {
    at <- joined$level == lv
    out[at] <- match_prior_sd(joined[at, , drop = FALSE], lv, prior_sd)
  }
  out
}

#' The columns a level's truth joins on, besides replication and condition
#' @noRd
level_keys <- function(level) {
  if (identical(level, "subject")) c("term", "id") else "term"
}

#' Match `truth` to the levels requested
#'
#' One level takes a data frame. Several take a named list with an
#' element per level, which is the shape of a `bmmtools_simulation`'s
#' `truth`, so it can be passed as it is.
#'
#' @return A named list of truth data frames, one per level.
#' @noRd
truth_by_level <- function(truth, level, call = rlang::caller_env()) {
  if (length(level) == 1L) {
    check_truth_frame(truth, call = call)
    return(stats::setNames(list(truth), level))
  }
  if (!is.list(truth) || is.data.frame(truth) || is.null(names(truth))) {
    cli::cli_abort(
      c(
        "With several levels, {.arg truth} must be a named list with an \\
         element for each level, not {.obj_type_friendly {truth}}.",
        i = "The {.field truth} of a {.cls bmmtools_simulation} has that \\
             shape."
      ),
      call = call
    )
  }
  missing <- setdiff(level, names(truth))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg truth} has no element for the level{?s} {.val {missing}}.",
      call = call
    )
  }
  truth[level]
}

#' @noRd
check_truth_frame <- function(truth, call = rlang::caller_env()) {
  if (!is.data.frame(truth)) {
    cli::cli_abort(
      "{.arg truth} must be a data frame, not {.obj_type_friendly {truth}}.",
      call = call
    )
  }
  invisible(truth)
}

#' The shared body of recover() and recover_subjects()
#' @noRd
score_recovery <- function(fits, truth, level, group, scale, links,
                           ci_level, drop_constants, call, error_call,
                           prior_sd = NULL) {
  estimates <- fill_optional_estimates(as_estimates_input(
    fits, level, group, ci_level, drop_constants,
    call = error_call
  ))
  truths <- truth_by_level(truth, level, call = error_call)
  # every input is checked before resolve_links() can print its message
  for (lv in level) {
    if (!any(estimates$level == lv)) {
      cli::cli_abort(
        "No estimates at level {.val {lv}} to score.",
        call = error_call
      )
    }
    check_truth(truths[[lv]], level_keys(lv), call = error_call)
  }
  prior_sd <- resolve_prior_sd(prior_sd, level, call = error_call)
  resolved <- resolve_links(fits, links, scale, call = error_call)

  pieces <- lapply(level, function(lv) {
    score_level(estimates, truths[[lv]], lv, resolved, error_call,
      prior_sd = prior_sd
    )
  })
  link_only <- intersect(c("sd", "effect"), level)
  if (length(link_only) > 0L && identical(resolved$scale, "natural")) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    what <- unname(c(
      sd = "Standard deviations", effect = "Effects"
    )[link_only])
    cli::cli_inform(c(
      "{.or {what}} are scored on the link scale.",
      i = "Their {.field scale} column reads {.val link}."
    ))
  }
  joined <- dplyr::bind_rows(pieces)
  inform_missing_prior_sd(joined, prior_sd)
  if (identical(resolved$scale, "natural")) {
    natural <- !joined$level %in% c("sd", "effect")
    inform_joint_link_terms(
      joint_link_terms(joined$term[natural], resolved$links)
    )
  }
  check_estimator_balance(joined)

  new_bmmtools_recovery(
    joined,
    scale = resolved$scale,
    ci_level = joined$ci_level[[1L]],
    call = call,
    error_call = error_call
  )
}

#' Warn when two estimators were not scored on the same subjects
#'
#' Comparing two estimators is only meaningful when both were scored on
#' the same people: `metric_bias()` and `metric_rmse()` drop incomplete
#' pairs in silence, so an estimator that failed on the hard subjects
#' would otherwise report a flattering bias computed on the easy ones and
#' nothing would say so (milestone 8, decision 40).
#'
#' What counts is the pair a metric can use, not the row. Decision 40
#' keeps a failed ML subject *as a row* with `estimate = NA`, so comparing
#' which ids are present finds nothing --- the id is always there and the
#' estimate is what went missing.
#'
#' The comparison is also keyed by the cell and the parameter, not pooled.
#' Subject ids repeat in every cell of a grid, so a whole cell's failed ML
#' fit would intersect away against the same ids in another cell.
#'
#' @noRd
check_estimator_balance <- function(x) {
  subjects <- x[x$level == "subject" & !is.na(x$id), , drop = FALSE]
  estimators <- unique(subjects$estimator)
  if (length(estimators) < 2L) {
    return(invisible(x))
  }
  usable <- subjects[
    !is.na(subjects$estimate) & !is.na(subjects$true_value), ,
    drop = FALSE
  ]
  # `condition` is filled by fill_optional_columns() inside the
  # constructor, which has not run yet, so the cell keys are read
  # defensively and always contribute a field
  part <- function(nm) {
    if (nm %in% names(usable)) {
      as.character(usable[[nm]])
    } else {
      rep("", nrow(usable))
    }
  }
  key <- paste(
    part("condition"), part("replication"), usable$term, usable$id,
    sep = "\r"
  )
  keys <- lapply(estimators, function(e) unique(key[usable$estimator == e]))
  shared <- Reduce(intersect, keys)
  unbalanced <- setdiff(unique(unlist(keys)), shared)
  if (length(unbalanced) > 0L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    ids <- unique(vapply(strsplit(unbalanced, "\r", fixed = TRUE), function(p) {
      p[[4L]]
    }, character(1)))
    cells <- length(unique(vapply(
      strsplit(unbalanced, "\r", fixed = TRUE),
      function(p) paste(p[1:2], collapse = "\r"), character(1)
    )))
    cli::cli_warn(c(
      "The estimators were not scored on the same subjects.",
      i = "Missing from at least one estimator: {.val {ids}}.",
      if (cells > 1L) {
        c(i = "In {cells} cells of the grid.")
      },
      i = "Metrics drop incomplete pairs, so the rows are not comparable \\
           until you filter to the subjects every estimator has."
    ))
  }
  invisible(x)
}

#' Score parameter recovery against known generating values
#'
#' `recover()` answers the question a model developer has to answer
#' before anything else: when the data are generated from known
#' parameters, does fitting the model give those parameters back? It
#' takes fits and truth and returns one row per fit and parameter, with
#' the estimate, its interval, the generating value, the signed error and
#' whether the interval covered.
#'
#' `recover_subjects()` is the person-level variant. It asks whether the
#' model orders *people* correctly, which is the question a reliability
#' analysis needs and which population-level recovery cannot answer.
#'
#' @param fits A `brmsfit` (so also a `bmmfit`), a list of them with one
#'   element per replication, or an estimates tibble from
#'   [extract_estimates()]. The tibble is accepted so that a scoring
#'   pipeline runs with no fitting package installed.
#' @param truth A data frame of generating values on the **link scale**,
#'   under bmm's own parameter names. `recover()` needs `term` and
#'   `true_value`; `recover_subjects()` also needs `id`. A `replication`
#'   column is used as a join key when present, and when it is absent the
#'   same generating values are scored against every replication. When
#'   `recover()` scores several levels, a named list with a data frame for
#'   each, such as the `truth` of a `bmmtools_simulation`.
#' @param level The levels `recover()` scores: `"population"` (the
#'   default), `"sd"` (the between-subject standard deviations),
#'   `"effect"` (the contrasts of a `coding = "contrast"` design), or
#'   several of them. `"sd"` and `"effect"` are always scored on the link
#'   scale, whatever `scale` says.
#' @param group The grouping factor subject-level estimates come from.
#' @param scale `"natural"` scores on the scale a reader interprets,
#'   `"link"` on the scale the model was estimated on. The choice
#'   matters: coverage is invariant to a monotone link but bias, RMSE and
#'   the correlations are not.
#' @param links A named character vector mapping a term to one of the
#'   link names [inverse_link()] understands. `NULL` reads the link table
#'   from a `bmmfit`; with no table available, scoring falls back to the
#'   link scale and says so. A term with no entry takes the link of the
#'   longest entry it starts with followed by `_` (`kappa_task1` takes
#'   the link of `kappa`), and is treated as `"identity"` when there is
#'   none.
#' @param ci_level The interval mass, passed to [extract_estimates()]
#'   when `fits` is a fit.
#' @param drop_constants Passed to [extract_estimates()]. Parameters the
#'   model fixed are dropped by default: scoring them would report a
#'   parameter as perfectly recovered that was never estimated.
#' @param prior_sd `NULL` (the default), or the prior SD on the link
#'   scale that each posterior SD is compared with for `contraction`. One
#'   of: a table with the columns `term`, `level` and `prior_sd_link`
#'   (and optionally `condition`), such as [prior_sd_table()] returns; a
#'   fit of the same model with `sample_prior = "only"`, whose posterior
#'   SDs are the prior SDs, read with [extract_estimates()] so its terms
#'   match; or a [prior_check()] with one prior set, whose cached fit is
#'   read. A fit that sampled the data is refused. Only
#'   [recover()] takes it: subject rows have no contraction (see
#'   `contraction` below).
#' @param ... Not used.
#'
#' @return A `bmmtools_recovery` object: a tibble subclass with the
#'   columns `term`, `estimate`, `ci_low`, `ci_high`, `ci_method`,
#'   `ci_level`, `rhat`, `ess_bulk`, `ess_tail`, `true_value`, `bias`,
#'   `covered`, `scale`, `level`, `id`, `converged`, `condition`,
#'   `estimator`, `ci_low_50`, `ci_high_50`, `covered_50`,
#'   `post_mean_link`, `post_sd_link`, `z`, `contraction` and
#'   `replication`.
#'
#'   `post_mean_link` and `post_sd_link` are the mean and SD of the
#'   posterior draws **on the link scale, whatever `scale` is**: neither
#'   is invariant under a nonlinear link, so neither is transformed with
#'   the estimate and its interval. `estimate` stays the posterior
#'   median. For a maximum-likelihood row they are the point estimate and
#'   its standard error; for a hand-built tibble without them, `NA`.
#'
#'   `z` is the posterior z-score, `(post_mean_link - truth) /
#'   post_sd_link` with the truth on the link scale. Across replications
#'   whose generating values are drawn from the prior, a calibrated
#'   posterior gives z mean 0 and SD 1; with generating values held fixed,
#'   as a recovery grid holds them, z also carries the prior's pull
#'   toward its centre, so a calibrated posterior can show a nonzero mean
#'   and an SD below 1 (see [summary.bmmtools_recovery()]). `contraction` is
#'   `1 - post_sd_link^2 / prior_sd_link^2`, the share of the prior
#'   variance the data removed: near 1 when the data decide the
#'   estimate, near 0 when the prior does, and below 0 when the posterior
#'   is wider than the prior. Both stay on the link scale. `z` is `NA`
#'   where the posterior SD is 0 or missing. `contraction` is `NA`
#'   without `prior_sd`, where it has no row for the term, for subject
#'   rows (a subject's posterior narrows through pooling as well as
#'   through its own data, so the ratio would not measure what the data
#'   did), and for maximum-likelihood rows, which have no prior.
#'
#'   `converged` is the verdict of [check_convergence()] with its
#'   default thresholds when `fits` are fit objects; to gate with other
#'   thresholds, call [extract_estimates()] with `converged =` first and
#'   pass the tibble. Call [summary()] on it for the per-parameter
#'   metrics.
#'
#'   `estimator` names how each row was produced and defaults to
#'   `"bayes"`. [summary()] groups by it, so two estimators of the same
#'   parameter --- a hierarchical posterior and a subject-wise
#'   maximum-likelihood fit, say --- can be bound together and scored
#'   against one truth without being pooled into a single bias and RMSE.
#'   Set it with `extract_estimates(estimator = )` or as a column on a
#'   hand-built tibble, then `dplyr::bind_rows()` the two and pass the
#'   result here. Note that this `estimator` is unrelated to the one in
#'   [extract_correlations()], which names how a *correlation* was read.
#'
#' @details
#' Standard deviations are always scored on the link scale, the scale
#' the model estimates them on. Under `scale = "natural"` a message says
#' so, their `scale` column reads `"link"`, and the other rows and the
#' object's `scale` attribute stay on the natural scale.
#'
#' So is a term whose link is `softmax`, such as `mixture3p`'s `thetat`
#' and `thetant`: they are log weights against a guessing weight of 0,
#' and a trial's probabilities are the softmax of the group, so no
#' inverse of one term gives its natural value. Under `scale = "natural"`
#' a message names them and their `scale` column reads `"link"`.
#'
#' A term in `truth` that no fit estimated produces a warning listing
#' what was available, and is dropped. A term a fit estimated that
#' `truth` does not mention is dropped silently, because fits routinely
#' estimate more than a simulation grid varies. Every term unmatched is
#' an error rather than an empty result.
#'
#' @examples
#' estimates <- tibble::tibble(
#'   term = c("kappa", "thetat"),
#'   estimate = c(2.1, 1.0), ci_low = c(1.6, 0.4), ci_high = c(2.6, 1.6),
#'   ci_method = "eti", ci_level = 0.95,
#'   rhat = 1, ess_bulk = 900, ess_tail = 900,
#'   level = "population", id = NA_character_
#' )
#' truth <- tibble::tibble(term = c("kappa", "thetat"), true_value = c(2, 1.1))
#'
#' recovery <- recover(
#'   estimates, truth,
#'   links = c(kappa = "log", thetat = "logit")
#' )
#' summary(recovery)
#'
#' @export
recover <- function(fits,
                    truth,
                    level = "population",
                    scale = c("natural", "link"),
                    links = NULL,
                    ci_level = 0.95,
                    drop_constants = TRUE,
                    prior_sd = NULL,
                    ...) {
  rlang::check_dots_empty()
  level <- rlang::arg_match(
    level, c("population", "effect", "sd"),
    multiple = TRUE
  )
  scale <- rlang::arg_match(scale)
  score_recovery(
    fits, truth,
    level = level, group = NULL, scale = scale, links = links,
    ci_level = ci_level, drop_constants = drop_constants,
    call = match.call(), error_call = rlang::current_env(),
    prior_sd = prior_sd
  )
}

#' @rdname recover
#' @export
recover_subjects <- function(fits,
                             truth,
                             group = "id",
                             scale = c("natural", "link"),
                             links = NULL,
                             ci_level = 0.95,
                             drop_constants = TRUE,
                             ...) {
  rlang::check_dots_empty()
  scale <- rlang::arg_match(scale)
  score_recovery(
    fits, truth,
    level = "subject", group = group, scale = scale, links = links,
    ci_level = ci_level, drop_constants = drop_constants,
    call = match.call(), error_call = rlang::current_env()
  )
}
