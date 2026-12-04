# Prior-predictive floor and ceiling rates for models fitted to one row per
# trial (#62).
#
# On one row per trial every cell sits at a bound of its own range, so a
# per-cell floor or ceiling rate describes the row format, not the prior.
# The unit here is a simulated subject: one (draw, subject) pair, judged on
# all of that subject's trials together. The definitions follow bmm's own
# recovery plans for these models.

#' Is a model fitted to one row per trial?
#'
#' bmm's constructor decides and records it in `other_vars$trial_level`;
#' data are never sniffed, because 0/1 counts with one trial per cell are
#' legal aggregated data. A model without the field (bmm 1.4.2 and
#' earlier) is aggregated.
#'
#' @noRd
is_trial_row <- function(model) {
  model_metadata(model)$trial_level
}

#' The per-subject definitions for trial-row models, keyed on the class
#'
#' Like [generator_for()]: one entry per base class. Each entry holds
#' `pairs`, a function `(yrep, data, rows, model)` for one subject's rows
#' that returns `list(floor, ceiling, index)`, one element per draw, or
#' `NULL` when the subject lacks the rows the definition needs; `index`,
#' whether an accuracy index is defined; and `reason`, the definition as
#' the card prints it.
#'
#' @return The entry, or `NULL` for a class with none.
#' @noRd
trial_row_entry <- function(model) {
  entries <- trial_row_entries()
  for (name in names(entries)) {
    if (inherits(model, name)) {
      return(entries[[name]])
    }
  }
  NULL
}

#' @noRd
trial_row_entries <- function() {
  list(
    sdt_yn = list(
      pairs = pairs_sdt_yn, index = TRUE, shape = "matrix",
      reason = paste(
        "ceiling = every signal trial \"old\" and every noise trial",
        "\"new\"; floor = one response on every trial; index = hit rate",
        "minus false-alarm rate."
      )
    ),
    sdt_mafc = list(
      pairs = pairs_sdt_mafc, index = TRUE, shape = "matrix",
      reason = paste(
        "ceiling = every trial correct; floor = every trial wrong;",
        "index = proportion correct."
      )
    ),
    sdt_rating = list(
      pairs = pairs_sdt_rating, index = TRUE, shape = "matrix",
      reason = paste(
        "ceiling = an AUC of 1 (every signal rating above every noise",
        "rating, ties counting one half); floor = one rating on every",
        "trial; index = AUC."
      )
    ),
    sdt_ranking = list(
      pairs = pairs_sdt_ranking, index = TRUE, shape = "array",
      reason = paste(
        "ceiling = the target ranked first on every trial; floor = the",
        "target ranked last on every trial; index = the share of trials",
        "with the target ranked first."
      )
    ),
    sdt_cdp = list(
      pairs = pairs_sdt_cdp, index = TRUE, shape = "array",
      reason = paste(
        "ceiling = every old item judged remember or know and every new",
        "item new; floor = one response category on every trial; index =",
        "the old-judgment rate on old items minus that on new items."
      )
    ),
    mpt = list(
      pairs = pairs_mpt, index = FALSE, shape = "array",
      reason = paste(
        "floor = one response category on every trial; the ceiling is NA,",
        "because a generic MPT model does not say which category is",
        "correct in each tree, and no accuracy index is reported."
      )
    )
  )
}

#' The `range_reason` of a trial-row default, naming the unit
#' @noRd
trial_row_reason <- function(entry) {
  paste(
    "Rates per simulated subject (draw \u00d7 subject), not per trial:",
    entry$reason
  )
}

#' Row means over the non-missing trials, `NA` where none is left
#' @noRd
trial_means <- function(x) {
  out <- rowMeans(x, na.rm = TRUE)
  out[is.nan(out)] <- NA_real_
  out
}

#' The signal and the noise rows of one subject
#'
#' bmm codes the stimulus 0 for noise and 1 for signal. A factor is read
#' through its labels, so a factor of `0`/`1` codes the same way.
#'
#' @return `NULL` when the subject has no signal or no noise row.
#' @noRd
stimulus_rows <- function(data, rows, model) {
  v <- data[[model_other_vars(model)$stimulus]][rows]
  if (is.factor(v)) v <- as.character(v)
  signal <- rows[!is.na(v) & v == 1]
  noise <- rows[!is.na(v) & v == 0]
  if (length(signal) == 0L || length(noise) == 0L) {
    return(NULL)
  }
  list(signal = signal, noise = noise)
}

#' Whether each draw gives one value on every non-missing trial
#' @noRd
one_value_throughout <- function(x) {
  apply(x, 1L, function(r) {
    r <- r[!is.na(r)]
    if (length(r) == 0L) NA else all(r == r[[1L]])
  })
}

#' The category of each (draw, trial) cell of one-hot draws, 1 to K
#' @noRd
one_hot_category <- function(yrep) {
  d <- dim(yrep)
  # a slice of one draw would drop to a vector
  slice <- function(k) matrix(yrep[, , k], nrow = d[[1L]], ncol = d[[2L]])
  Reduce(`+`, lapply(seq_len(d[[3L]]), function(k) slice(k) * k))
}

#' @noRd
pairs_sdt_yn <- function(yrep, data, rows, model) {
  sides <- stimulus_rows(data, rows, model)
  if (is.null(sides)) {
    return(NULL)
  }
  hit <- trial_means(yrep[, sides$signal, drop = FALSE])
  fa <- trial_means(yrep[, sides$noise, drop = FALSE])
  list(
    floor = hit == fa & (hit == 0 | hit == 1),
    ceiling = hit == 1 & fa == 0,
    index = hit - fa
  )
}

#' @noRd
pairs_sdt_mafc <- function(yrep, data, rows, model) {
  correct <- trial_means(yrep[, rows, drop = FALSE])
  list(floor = correct == 0, ceiling = correct == 1, index = correct)
}

#' @noRd
pairs_sdt_rating <- function(yrep, data, rows, model) {
  sides <- stimulus_rows(data, rows, model)
  if (is.null(sides)) {
    return(NULL)
  }
  auc <- apply(
    yrep[, c(sides$signal, sides$noise), drop = FALSE], 1L, function(r) {
      s <- r[seq_along(sides$signal)]
      n <- r[-seq_along(sides$signal)]
      s <- s[!is.na(s)]
      n <- n[!is.na(n)]
      n1 <- length(s)
      n0 <- length(n)
      if (n1 == 0L || n0 == 0L) {
        return(NA_real_)
      }
      # Mann-Whitney: average ranks count a tie as one half
      (sum(rank(c(s, n))[seq_len(n1)]) - n1 * (n1 + 1) / 2) / (n1 * n0)
    }
  )
  list(
    floor = one_value_throughout(yrep[, rows, drop = FALSE]),
    ceiling = auc == 1,
    index = auc
  )
}

#' @noRd
pairs_sdt_ranking <- function(yrep, data, rows, model) {
  # the last rank of a trial is its set size: a column of `data` when
  # other_vars$m names one (each trial's rank runs 1 to its own size),
  # else the array's category count
  m <- model_other_vars(model)$m
  last <- if (is.character(m) && length(m) == 1L && m %in% names(data)) {
    matrix(data[[m]][rows],
      nrow = dim(yrep)[[1L]], ncol = length(rows),
      byrow = TRUE
    )
  } else {
    dim(yrep)[[3L]]
  }
  rank <- one_hot_category(yrep)[, rows, drop = FALSE]
  first <- trial_means(rank == 1)
  list(
    floor = trial_means(rank == last) == 1,
    ceiling = first == 1,
    index = first
  )
}

#' @noRd
pairs_sdt_cdp <- function(yrep, data, rows, model) {
  sides <- stimulus_rows(data, rows, model)
  if (is.null(sides)) {
    return(NULL)
  }
  # bmm orders the categories new1..new<n_new> first (develop renames them
  # cdp1..cdpK, so the names are not read); every other category is an
  # "old" judgment (remember, know, or guess)
  old_k <- seq_len(dim(yrep)[[3L]]) > model_other_vars(model)$n_new
  old <- rowSums(yrep[, , old_k, drop = FALSE], dims = 2L)
  hit <- trial_means(old[, sides$signal, drop = FALSE])
  fa <- trial_means(old[, sides$noise, drop = FALSE])
  category <- one_hot_category(yrep)[, rows, drop = FALSE]
  list(
    floor = one_value_throughout(category),
    ceiling = hit == 1 & fa == 0,
    index = hit - fa
  )
}

#' @noRd
pairs_mpt <- function(yrep, data, rows, model) {
  category <- one_hot_category(yrep)[, rows, drop = FALSE]
  n <- nrow(category)
  list(
    floor = one_value_throughout(category),
    ceiling = rep(NA, n),
    index = rep(NA_real_, n)
  )
}

#' The subject column: the formula's single grouping factor
#'
#' Collected from every `|` and `||` term of every formula in a
#' `bmmformula` (or a single formula). `gr(id, ...)` counts as `id`.
#'
#' @return A character vector of the distinct grouping factors.
#' @noRd
formula_groups <- function(formula) {
  forms <- list()
  collect <- function(x) {
    if (inherits(x, "formula")) {
      forms[[length(forms) + 1L]] <<- x
    } else if (is.list(x)) {
      lapply(x, collect)
    }
    invisible(NULL)
  }
  collect(if (inherits(formula, "formula")) formula else unclass(formula))
  bars <- function(e) {
    if (!is.call(e)) {
      return(character())
    }
    op <- as.character(e[[1L]])[[1L]]
    if (op %in% c("|", "||")) {
      group <- e[[3L]]
      if (is.call(group) && identical(as.character(group[[1L]]), "gr")) {
        group <- group[[2L]]
      }
      return(all.vars(group))
    }
    unlist(lapply(as.list(e)[-1L], bars))
  }
  unique(unlist(lapply(forms, function(f) bars(f[[length(f)]]))))
}

#' The per-subject rows of one prior set's draws
#'
#' @param entry From [trial_row_entry()].
#' @param subject The subject column, or `NULL` when none is known; the
#'   statistics are then `NA`.
#' @param tell A function `(kind, ...)` that informs once per call.
#' @noRd
trial_row_summary <- function(yrep, data, model, entry, subject, tell) {
  statistics <- c(
    "floor_rate", "ceiling_rate", "bound_rate_any",
    if (entry$index) c("index_q05", "index_q50", "index_q95")
  )
  empty <- tibble::tibble(
    response = "per subject", statistic = statistics,
    value = NA_real_
  )
  if (is.null(subject)) {
    return(empty)
  }
  array_draws <- is.array(yrep) && length(dim(yrep)) == 3L
  shape_ok <- if (identical(entry$shape, "array")) {
    array_draws
  } else {
    is.matrix(yrep)
  }
  if (!shape_ok) {
    tell("shape", class(model))
    return(empty)
  }
  stimulus <- model_other_vars(model)$stimulus
  if (!is.null(stimulus) && !stimulus %in% names(data)) {
    tell("stimulus", stimulus)
    return(empty)
  }
  by_subject <- split(seq_len(nrow(data)), data[[subject]], drop = TRUE)
  pairs <- lapply(by_subject, entry$pairs,
    yrep = yrep, data = data,
    model = model
  )
  lacking <- vapply(pairs, is.null, logical(1))
  if (any(lacking)) {
    tell("missing_cells", sum(lacking))
  }
  pairs <- pairs[!lacking]
  pick <- function(part) unlist(lapply(pairs, `[[`, part), use.names = FALSE)
  floor <- pick("floor")
  ceiling <- pick("ceiling")
  index <- pick("index")
  rate <- function(x) {
    if (length(x) == 0L || all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  }
  both <- !is.na(floor) & !is.na(ceiling)
  values <- c(
    rate(floor), rate(ceiling),
    if (any(both)) mean(floor[both] | ceiling[both]) else NA_real_,
    if (entry$index) {
      if (all(is.na(index))) {
        rep(NA_real_, 3L)
      } else {
        stats::quantile(index, c(0.05, 0.5, 0.95),
          na.rm = TRUE,
          names = FALSE
        )
      }
    }
  )
  tibble::tibble(
    response = "per subject", statistic = statistics,
    value = as.double(values)
  )
}

#' The default summary for a trial-row model without a given range
#'
#' Messages are given once per [prior_check()] call, not once per prior
#' set, so the closure remembers what it has said.
#'
#' @noRd
trial_row_prior_summary <- function(model, formula) {
  entry <- trial_row_entry(model)
  told <- new.env(parent = emptyenv())
  tell <- function(kind, detail) {
    if (isTRUE(told[[kind]])) {
      return(invisible(NULL))
    }
    assign(kind, TRUE, envir = told)
    trial_row_inform(kind, detail)
  }
  function(yrep, data) {
    if (is.null(entry)) {
      tell("unknown", class(model))
      return(trial_row_unknown_rows(yrep, model))
    }
    groups <- if (is.null(formula)) character() else formula_groups(formula)
    subject <- if (length(groups) == 1L && groups %in% names(data)) groups
    if (is.null(subject)) {
      tell("no_subject", groups)
    }
    trial_row_summary(yrep, data, model, entry, subject, tell)
  }
}

#' Per-cell quantiles and `NA` rates for a trial-row model with no entry
#'
#' The response values are real, so their quantiles are reported; no
#' per-cell rate is, because on one row per trial every cell sits at a
#' bound of its own range.
#'
#' @noRd
trial_row_unknown_rows <- function(yrep, model) {
  shaped <- yrep_list(yrep, model)
  dplyr::bind_rows(lapply(names(shaped), function(name) {
    quantiles <- stats::quantile(
      shaped[[name]], c(0.5, 0.9, 0.95),
      na.rm = TRUE, names = FALSE
    )
    tibble::tibble(
      response = name,
      statistic = c("floor_rate", "ceiling_rate", "q50", "q90", "q95"),
      value = c(NA_real_, NA_real_, quantiles)
    )
  }))
}

#' The informs of the trial-row default, each with its own class
#' @noRd
trial_row_inform <- function(kind, detail) {
  hint <- "Give {.arg range}, or a {.arg summary} of your own."
  switch(kind,
    unknown = cli::cli_inform(
      c(
        "bmmtools knows no per-subject floor or ceiling for trial rows of \\
         a {.cls {detail}} model.",
        i = hint
      ),
      class = "bmmtools_message_trial_row_unknown"
    ),
    no_subject = cli::cli_inform(
      c(
        if (length(detail) == 0L) {
          "The formula names no grouping factor, so the subject of each \\
           trial row is unknown and the per-subject rates are {.code NA}."
        } else if (length(detail) == 1L) {
          "The grouping factor {.val {detail}} is not in {.arg data}, so \\
           the per-subject rates are {.code NA}."
        } else {
          "The formula names the grouping factors {.val {detail}}; the \\
           per-subject rates need exactly one, so they are {.code NA}."
        },
        i = "Give a {.arg summary} of your own."
      ),
      class = "bmmtools_message_no_subject"
    ),
    missing_cells = cli::cli_inform(
      c(
        "{detail} simulated subject{?s} {?has/have} no signal or no noise \\
         trial, so {?its/their} draws are left out of the per-subject \\
         rates and quantiles."
      ),
      class = "bmmtools_message_missing_cells"
    ),
    stimulus = cli::cli_inform(
      c(
        "The stimulus column {.val {detail}} is not in {.arg data}, so the \\
         per-subject rates are {.code NA}.",
        i = hint
      ),
      class = "bmmtools_message_trial_row_column"
    ),
    shape = cli::cli_inform(
      c(
        "The prior-predictive draws of the {.cls {detail}} model do not \\
         have the shape its per-subject rates are defined on, so they are \\
         {.code NA}.",
        i = hint
      ),
      class = "bmmtools_message_trial_row_shape"
    )
  )
}
