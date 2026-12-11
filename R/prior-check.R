# Prior predictive checks on the observable scale.
#
# A prior on kappa is uninterpretable; the same prior read as "89% of
# prior draws imply chance-level responding" is not. The draws come from
# bmm(sample_prior = "only") through fit_cached(), not from an R-side
# parser of prior strings, so the prior being checked is exactly the
# prior bmm fits with, for every prior brms accepts.

#' Normalise the `prior` argument into a named list of sets
#'
#' A `brmsprior` is a data frame and a data frame is a list, so the class
#' is tested before the list.
#'
#' @noRd
prior_sets <- function(prior, call = rlang::caller_env()) {
  if (is.null(prior)) {
    return(list(default = NULL))
  }
  if (inherits(prior, "brmsprior")) {
    return(list(user = prior))
  }
  if (is.data.frame(prior) || !is.list(prior)) {
    cli::cli_abort(
      "{.arg prior} must be a {.cls brmsprior}, a named list of them, \\
       or {.code NULL}, not {.obj_type_friendly {prior}}.",
      call = call
    )
  }
  names(prior) <- names(prior) %||% rep("", length(prior))
  if (length(prior) == 1L && !nzchar(names(prior))) {
    names(prior) <- "user"
  }
  if (any(!nzchar(names(prior)))) {
    cli::cli_abort(
      c(
        "Every element of {.arg prior} needs a name.",
        i = "The name labels every row the set contributes."
      ),
      call = call
    )
  }
  reserved <- intersect(names(prior), c("response", "statistic", "difference"))
  if (length(reserved) > 0L) {
    cli::cli_abort(
      "A prior set cannot be called {.val {reserved}}: {.fn summary} makes \\
       one column per set and those names are taken.",
      call = call
    )
  }
  prior
}

#' Prior-predictive draws from a fit
#'
#' An internal generic rather than a direct call to
#' `brms::posterior_predict()`. bmm's mock backend returns a `bmmfit`
#' whose `$fit` is a bare number, so `posterior_predict()` cannot run on
#' it (measured 2026-09-08); without an injection point the prediction
#' step would either go untested or force the suite to compile Stan.
#'
#' @noRd
prior_predict_draws <- function(fit, ndraws, seed = NULL, ...) {
  UseMethod("prior_predict_draws")
}

#' @noRd
#' @export
prior_predict_draws.default <- function(fit, ndraws, seed = NULL,
                                        model = NULL, ...) {
  rlang::check_installed("brms", "to draw from the prior predictive.")
  ndraws <- min(ndraws, brms::ndraws(fit))
  failure <- NULL
  if (!is.null(model) && draws_observables(model)) {
    joint <- tryCatch(
      with_seed_if(seed, {
        sims <- joint_observables(fit, model, ndraws)
        spec <- observable_spec(model)
        y <- names(spec$observed)[spec$observed == "Y"]
        if (is.null(sims[[y]])) {
          stop("bmm returned no draws of the response observable.")
        }
        yrep <- sims[[y]]
        attributes(yrep) <- list(dim = dim(yrep), observables = sims)
        yrep
      }),
      error = function(e) e
    )
    if (!inherits(joint, "error")) {
      return(joint)
    }
    failure <- conditionMessage(joint)
  }
  yrep <- with_seed_if(seed, brms::posterior_predict(fit, ndraws = ndraws))
  attr(yrep, "pp_simulate_error") <- failure
  yrep
}

#' Shape what the prediction step returned into one matrix per response
#'
#' The array branch is written from brms's documented multivariate shape,
#' not from a measurement: no model in the adapter table was observed
#' returning one.
#'
#' @noRd
yrep_list <- function(yrep, model, call = rlang::caller_env()) {
  if (is.matrix(yrep)) {
    name <- model_response_columns(model)[[1L]] %||% "response"
    return(stats::setNames(list(yrep), name))
  }
  if (is.array(yrep) && length(dim(yrep)) == 3L) {
    k <- dim(yrep)[[3L]]
    # a multinomial model (m3, sdt_ranking) has one slice per category
    cats <- model_resp_vars(model)$resp_cats %||% count_total_columns(model)
    names_k <- dimnames(yrep)[[3L]] %||%
      (if (length(cats) == k) cats) %||%
      paste0("response_", seq_len(k))
    out <- lapply(seq_len(k), function(i) yrep[, , i, drop = TRUE])
    return(stats::setNames(out, names_k))
  }
  cli::cli_abort(
    c(
      "The prior-predictive draws must be a matrix or a 3-dimensional \\
       array, not {.obj_type_friendly {yrep}}.",
      i = "{.fn prior_predict_draws} returns what \\
           {.fn brms::posterior_predict} gives for the model."
    ),
    call = call
  )
}

#' Floor and ceiling of a model's response, or `NA` when it has none
#'
#' A table keyed on the model class, like [generator_for()]. `ceiling`
#' may be a vector along the rows of `data`, which is what a count model
#' needs: the ceiling is that row's number of trials.
#'
#' @noRd
response_range <- function(model, data, call = rlang::caller_env()) {
  none <- function(why) {
    cli::cli_inform(c(
      why,
      i = "Give {.arg range}, or a {.arg summary} of your own, for floor \\
           and ceiling rates."
    ))
    list(floor = NA_real_, ceiling = NA_real_)
  }
  # one row per trial: every cell sits at a bound of its own range, so no
  # per-cell range is given; the per-subject default (or its inform) says
  # why the cell rates are absent
  if (is_trial_row(model)) {
    return(list(floor = NA_real_, ceiling = NA_real_))
  }
  # every circular model, whichever version, answers on the circle; read
  # before the adapter, which a version it cannot simulate does not have
  if (inherits(model, "circular")) {
    return(list(floor = -pi, ceiling = pi))
  }
  key <- adapter_name(model)
  # The response-time models have no ceiling to give. cswald joined
  # adapter_classes() in 0.2.0 and has to be named here: without it the
  # count branch below would run, find no `n_trials` column and report a
  # missing column rather than an absent range.
  if (is.na(key) || key %in% c("ddm", "ezdm", "ezdm_4par", "cswald")) {
    return(none(
      "No response range is known for a model of class {.cls {class(model)}}."
    ))
  }
  # m3 and sdt_ranking: a count per category out of the row's trials, which
  # bmm takes to be the row's total, reading NA as 0 (check_data.m3(),
  # check_data.sdt_ranking())
  if (key %in% c("m3", "sdt_ranking")) {
    resp <- model_resp_vars(model)
    cats <- unname(resp$resp_cats %||% resp$response)
    missing <- setdiff(cats, names(data))
    if (length(missing) > 0L) {
      return(none(
        "The column{?s} {.val {missing}} {?is/are} not in {.arg data}, so \
         the ceiling of the response counts is unknown."
      ))
    }
    counts <- as.matrix(as.data.frame(data)[cats])
    return(list(floor = 0, ceiling = unname(rowSums(counts, na.rm = TRUE))))
  }
  # sdt_yn and sdt_mafc: a count out of the trials in that row
  column <- model_other_vars(model)$n_trials
  if (is.null(column) || !is.character(column) || !column %in% names(data)) {
    return(none(
      "The column {.val {column %||% 'n_trials'}} is not in {.arg data}, \\
       so the ceiling of the response count is unknown."
    ))
  }
  list(floor = 0, ceiling = as.double(data[[column]]))
}

#' Accept a range as a pair or as a list, and give back a list
#' @noRd
as_range <- function(range, call = rlang::caller_env()) {
  if (is.list(range)) {
    return(list(floor = range$floor, ceiling = range$ceiling))
  }
  # `c(NA, NA)` is logical, and "no bounds are known" is a range a caller
  # may reasonably state
  numeric_enough <- is.numeric(range) || all(is.na(range))
  if (!numeric_enough || length(range) != 2L) {
    cli::cli_abort(
      "{.arg range} must be a numeric vector of two values, the floor and \\
       the ceiling of the response, or {.code NULL}.",
      call = call
    )
  }
  list(floor = range[[1L]], ceiling = range[[2L]])
}

#' The share of draws at or beyond a bound that may vary by column
#' @noRd
bound_rate <- function(yrep, bound, side) {
  if (is.null(bound) || all(is.na(bound))) {
    return(NA_real_)
  }
  limit <- matrix(bound, nrow = nrow(yrep), ncol = ncol(yrep), byrow = TRUE)
  hit <- if (identical(side, "floor")) yrep <= limit else yrep >= limit
  mean(hit, na.rm = TRUE)
}

#' The rows each rank column of a ranking design predicts
#'
#' `sdt_ranking` whose `m` names a column ranks only the first `m` items
#' of a row, and the rank columns beyond are structural zeros, or `NA`,
#' which bmm's data check accepts there too (`check_data.sdt_ranking()`).
#' Read as draws they count as floor performance and pull the quantiles
#' down: with half the rows at `m = 2` and every prediction a 5, `k3` and
#' `k4` reported a floor rate of 0.5 and a median of 2.5 (measured
#' 2026-10-25). A numeric `m` needs no mask, because bmm's constructor
#' asks for exactly `m` rank columns.
#'
#' Without the `m` column nothing tells a prediction from a structural
#' cell, so no row counts and every statistic of the rank columns is `NA`.
#' bmm refuses an `NA` set size, so an `NA` here masks nothing.
#'
#' @param n_rows The number of rows the draws hold, so that a missing
#'   column still gives a mask of the right length.
#' @return `NULL` when nothing is masked, otherwise one logical vector per
#'   rank column, `TRUE` on the rows that predict that rank.
#' @noRd
ranking_rows <- function(model, data, n_rows, quiet = FALSE) {
  column <- model_other_vars(model)$m
  ranking <- identical(adapter_name(model), "sdt_ranking")
  if (!ranking || !is.character(column)) {
    return(NULL)
  }
  ranks <- unname(model_resp_vars(model)$response)
  if (!column %in% names(data)) {
    if (!quiet) {
      cli::cli_inform(c(
        "The set-size column {.val {column}} is not in {.arg data}, so \\
         the rank columns beyond a row's set size cannot be told from \\
         predictions; their statistics are {.code NA}.",
        i = "Give the column, or a {.arg summary} of your own."
      ))
    }
    return(stats::setNames(
      rep(list(rep(FALSE, n_rows)), length(ranks)), ranks
    ))
  }
  m <- as.double(data[[column]])
  stats::setNames(
    lapply(seq_along(ranks), function(k) is.na(m) | k <= m),
    ranks
  )
}

#' The default prior-predictive summary
#'
#' Returns the `function(yrep, data)` the user contract names; the range
#' and the model reach it through the closure rather than through extra
#' arguments.
#'
#' For a discrete response the two rates are the share of
#' prior-predictive draws implying floor or ceiling performance. For a
#' continuous response exact equality to a boundary has probability zero,
#' so they report the mass outside the support, which is `0` unless the
#' model is wrong, and the quantiles are what carries the information.
#' The rows a ranking design does not ask a rank of are left out of that
#' rank's statistics ([ranking_rows()]).
#'
#' A trial-row model (`other_vars$trial_level`) with no range given
#' (`range = NULL`) takes the per-subject path instead
#' ([trial_row_prior_summary()]); its subject is the single grouping factor
#' of `formula`.
#'
#' @noRd
default_prior_summary <- function(range, model, formula = NULL) {
  if (is.null(range) && is_trial_row(model)) {
    return(trial_row_prior_summary(model, formula))
  }
  range <- as_range(range)
  # prior_check() calls the summary once per prior set on the same data,
  # so a missing set-size column is reported once, not once per set
  told <- FALSE
  function(yrep, data, observables = NULL) {
    shaped <- yrep_list(yrep, model)
    rows <- ranking_rows(model, data, ncol(shaped[[1L]]), quiet = told)
    told <<- TRUE
    pieces <- lapply(names(shaped), function(name) {
      values <- shaped[[name]]
      if (!is.null(rows)) {
        # logical NA keeps an integer matrix integer; na.rm drops it below
        values[, !rows[[name]]] <- NA
      }
      rates <- c(
        bound_rate(values, range$floor, "floor"),
        bound_rate(values, range$ceiling, "ceiling")
      )
      if (!is.null(rows)) {
        # a rank no row reaches leaves mean(logical(0)), which is NaN
        rates[is.nan(rates)] <- NA_real_
      }
      quantiles <- stats::quantile(
        values, c(0.5, 0.9, 0.95),
        na.rm = TRUE, names = FALSE
      )
      tibble::tibble(
        response = name,
        statistic = c("floor_rate", "ceiling_rate", "q50", "q90", "q95"),
        value = c(rates, quantiles)
      )
    })
    out <- dplyr::bind_rows(pieces)
    if (is.null(observables)) {
      return(out)
    }
    dplyr::bind_rows(out, observable_rows(observables, model))
  }
}

#' Check that a summary function returned what the contract asks for
#' @noRd
check_summary_result <- function(out, set, call = rlang::caller_env()) {
  if (!is.data.frame(out)) {
    cli::cli_abort(
      "{.arg summary} must return a data frame, \\
       not {.obj_type_friendly {out}}.",
      call = call
    )
  }
  missing <- setdiff(c("statistic", "value"), names(out))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg summary} must return the column{?s} {.val {missing}}.",
        i = "It returned {.val {names(out)}} for the prior set \\
             {.val {set}}."
      ),
      call = call
    )
  }
  invisible(out)
}

#' The class a prior row belongs to, as one string
#'
#' A coefficient row and the class-level row that covers it agree on
#' class, group, parameter and distributional parameter, and differ only
#' in `coef`. Pasting those four gives a key the two share. Columns brms
#' did not return count as empty, so a table without `nlpar` still keys.
#'
#' @noRd
prior_class_key <- function(priors) {
  cols <- c("class", "group", "nlpar", "dpar")
  parts <- lapply(cols, function(col) {
    if (col %in% names(priors)) as.character(priors[[col]]) else ""
  })
  do.call(paste, c(parts, list(sep = "\r")))
}

#' The population-level coefficients of a prior table with no proper prior
#'
#' The row logic of `check_improper_priors()`, apart from bmm, so that it
#' can be tested on a table built by hand: from bmm 1.4.1 every model's
#' default priors give slopes a proper class-level prior (measured
#' 2026-10-24: `mixture2p`'s `kappa` effects `normal(0, 1)`), and
#' `default_prior()` refills an empty user prior, so no real model yields
#' a flat coefficient any more.
#'
#' @param priors A prior table as `bmm::default_prior()` returns it, as a
#'   data frame; `NULL` or one without `class`, `coef` and `prior` gives
#'   none.
#' @return The flat coefficients, each as `"<coef> (<nlpar>)"` when it
#'   belongs to a non-linear parameter.
#' @noRd
improper_prior_slopes <- function(priors) {
  needed <- c("class", "coef", "prior")
  if (is.null(priors) || !all(needed %in% names(priors))) {
    return(character())
  }
  proper <- nzchar(priors$prior) & priors$prior != "(flat)"
  key <- prior_class_key(priors)
  covered <- key %in% key[proper & !nzchar(priors$coef)]
  flat <- priors$class == "b" & nzchar(priors$coef) &
    priors$coef != "Intercept" & !proper & !covered
  if (!any(flat)) {
    return(character())
  }
  # the parameter: nlpar on bmm 1.4.1, dpar from 1.5.0 (#52)
  column <- function(name) {
    v <- as.character(priors[[name]] %||% rep("", nrow(priors)))
    v[is.na(v)] <- ""
    v
  }
  parameter <- ifelse(
    nzchar(column("nlpar")), column("nlpar"), column("dpar")
  )[flat]
  ifelse(
    nzchar(parameter),
    paste0(priors$coef[flat], " (", parameter, ")"),
    priors$coef[flat]
  )
}

#' Warn about population-level slopes with no proper prior
#'
#' `sample_prior = "only"` samples every parameter, so a flat slope has
#' nothing to sample from. Whether brms refuses outright was not measured
#' --- establishing it needs a compile, which no test here may do --- so
#' this warns and lets the fitter have the last word.
#'
#' brms leaves a coefficient row's `prior` empty when the class-level row
#' of the same class carries the prior, so an empty string alone does not
#' mean flat. A coefficient is flat only when nothing at its own level and
#' nothing at its class level is proper.
#'
#' @noRd
check_improper_priors <- function(formula, data, model, sets) {
  if (!rlang::is_installed("bmm")) {
    return(invisible(NULL))
  }
  for (set in names(sets)) {
    priors <- tryCatch(
      as.data.frame(
        bmm::default_prior(formula, data, model, prior = sets[[set]])
      ),
      error = function(e) NULL
    )
    slopes <- improper_prior_slopes(priors)
    if (length(slopes) > 0L) {
      cli::cli_warn(c(
        "The prior set {.val {set}} leaves {.val {slopes}} without a \\
         proper prior.",
        i = "{.code sample_prior = \"only\"} samples every parameter; a \\
             flat prior has nothing to sample from."
      ))
    }
  }
  invisible(NULL)
}

#' A file name that survives being a prior set's name
#' @noRd
set_path <- function(base, set) {
  paste0(base, "-", gsub("[^A-Za-z0-9._-]+", "_", set))
}

#' Fit one prior set from the prior alone
#' @noRd
prior_fit <- function(set, prior, formula, data, model, base, refit, seed,
                      dots, fitter, call = rlang::caller_env()) {
  args <- c(
    list(
      formula = formula, data = data, model = model,
      file = set_path(base, set), prior = prior, refit = refit,
      sample_prior = "only", .fitter = fitter
    ),
    if (!is.null(seed)) list(seed = seed),
    dots
  )
  withCallingHandlers(
    tryCatch(
      rlang::exec(fit_cached, !!!args),
      error = function(e) {
        cli::cli_abort(
          c(
            "Fitting the prior set {.val {set}} failed.",
            i = "{.code sample_prior = \"only\"} needs a proper prior on \\
                 every parameter it samples."
          ),
          parent = e, call = call
        )
      }
    ),
    bmmtools_cache_message = function(m) NULL
  )
}

#' Check what the priors say the data should look like
#'
#' The question to ask before fitting anything: a prior on a link-scale
#' parameter is not interpretable, and the same prior expressed as "this
#' share of prior draws implies chance-level responding" is. Draws come
#' from `bmm(sample_prior = "only")` through [fit_cached()], so the prior
#' being checked is exactly the prior bmm fits with --- exact for every
#' prior brms accepts, and it gives predictions on the observable scale
#' for free.
#'
#' @param model A `bmmodel`, built with the column names `data` uses.
#' @param formula The `bmmformula` you intend to fit. The prior a model
#'   needs depends on it, so there is no default.
#' @param data The design the prior is checked over. The response column
#'   must exist because brms builds its Stan data from it; its values do
#'   not enter the prior draws, and are used only as the observed
#'   reference in [plot_prior_check()].
#' @param prior `NULL` checks bmm's own defaults. A `brmsprior` checks
#'   that one. A **named** list runs one fit per element and compares
#'   them, a `NULL` element meaning bmm's defaults, so
#'   `list(default = NULL, tight = my_prior)` is the usual comparison.
#' @param summary A function `(yrep, data)` returning a data frame with
#'   at least `statistic` and `value`, and optionally `response`. `NULL`
#'   uses the default: the share of draws at the floor and at the ceiling
#'   of the response, and the 50th, 90th and 95th percentiles of the
#'   prior-predicted observable. A function with a third argument named
#'   `observables` also receives the observables bmm simulates jointly
#'   (see Details), as a named list of draws by rows matrices, or `NULL`.
#' @param n_draws Prior-predictive draws kept per prior set. More than
#'   the fit holds is reported and capped, not refused.
#' @param range The floor and the ceiling of the response, as two
#'   numbers. `NULL` derives them from the model where they are known:
#'   `0` and the trial count for `sdt_yn` and `sdt_mafc`, `0` and each
#'   row's total for `m3` and `sdt_ranking`, `-pi` and `pi` for
#'   `mixture2p`, `sdm`, `mixture3p` and `imm`. Where they are not known
#'   (the response-time models among them) the two rates are `NA` rather
#'   than invented. For a model fitted to one row per trial, `NULL` judges
#'   floor and ceiling per simulated subject instead (see Details); a range
#'   given there keeps the per-cell meaning.
#' @param file Where to cache the fits. `NULL` uses a temporary file, so
#'   the compile is reused within the session and nothing is left behind;
#'   a path caches durably and each set gets `<file>-<set>`.
#' @param refit Passed to [fit_cached()].
#' @param seed Passed to the fitter, where it enters the cache key, and
#'   used around the draw subsample so that the same seed keeps the same
#'   `n_draws`. `NULL` leaves the random number generator alone and is
#'   recorded as `NA`.
#' @param ... Passed to [fit_cached()] and on to the fitter: `chains`,
#'   `iter`, `backend`, `cores`. `sample_prior` is set here and giving it
#'   is an error.
#' @param .fitter The fitting function, `bmm::bmm()` by default. Tests
#'   inject a stand-in so that no model is compiled.
#'
#' @return A `bmmtools_prior_check` tibble, one row per prior set,
#'   response and statistic, with the columns `prior`, `response`,
#'   `statistic` and `value`. It carries the draws themselves as an
#'   attribute, because a summary cannot be plotted as a distribution,
#'   along with `brms::prior_summary()` of each fit --- the prior that
#'   actually produced the draws, rather than the one that was asked for.
#'
#' @details
#' A population-level slope left without a proper prior is warned about
#' before fitting: `sample_prior = "only"` samples every parameter and a
#' flat prior has nothing to sample from. It is a warning rather than an
#' error because bmm's defaults cover the intercepts and the group-level
#' SDs, and only a slope you added is likely to be missing.
#'
#' A floor or ceiling rate is meaningful for a **discrete** response --- a
#' count out of `n_trials` --- where it is the share of prior draws
#' implying perfect or floor performance. For a **continuous** response
#' exact equality to a boundary has probability zero and the quantiles
#' are what to read. For `sdt_ranking` whose `m` names a column, the rank
#' columns beyond a row's set size are not predictions, and the default
#' summary leaves those cells out of that rank's rates and quantiles.
#'
#' **One row per trial.** A model bmm builds for trial-level data (from
#' bmm 1.5.0: `sdt_yn`, `sdt_mafc`, `sdt_rating`, `sdt_ranking`, `sdt_cdp`
#' and `mpt` without count columns; bmm marks them in
#' `other_vars$trial_level`) has every cell at a bound of its own range, so
#' per-cell rates would describe the row format, not the prior. With
#' `range = NULL` and no `summary`, the default counts (draw, subject)
#' pairs instead, under `response = "per subject"`: `floor_rate`,
#' `ceiling_rate`, `bound_rate_any` (either), and `index_q05`, `index_q50`
#' and `index_q95` of a per-subject accuracy index. The ceiling is the best
#' outcome on every trial (for `sdt_yn`, every signal trial "old" and every
#' noise trial "new"); the floor is one response on every trial (`sdt_yn`,
#' `sdt_rating`, `sdt_cdp`, `mpt`) or the worst outcome on every trial
#' (`sdt_mafc`, `sdt_ranking`). `mpt` has no ceiling and no index, because
#' a generic tree does not say which category is correct. The subject is
#' the single grouping factor of `formula`; with none, or with more than
#' one (nested or crossed, as in `(1 | id) + (1 | item)`), the rates are
#' `NA` and an inform says so. The result's `range_reason` attribute states the
#' definitions, and its `rate_unit` attribute is `"subject"` (`"cell"` for
#' the per-cell rates, `NA` for a summary of your own). A trial-row model
#' bmmtools has no definition for gets `NA` rates beside its per-cell
#' quantiles.
#'
#' **Several observables.** For a model whose observables bmm simulates
#' jointly (`ddm`, `cswald`, `ezdm`, and `ezcdm` where bmm provides it),
#' the draws come from bmm's joint simulator, so the default summary also
#' reports the 50th, 90th and 95th percentiles of every simulated
#' observable bmm compares with data, each under the observable's name, and
#' two rates where the observables exist. `rt_sd_small_rate` is the share of
#' (draw, row) cells whose response-time SD is below 5 % of the mean
#' (more with many trials, from 30 trials on): such a prior puts mass on
#' response times the decision process hardly shapes, where hierarchical
#' fits can stop converging. `angle_uniform_rate` is the share of cells whose
#' circular variance reaches the 5 % quantile of uniformly random angles,
#' so that the angles cannot be told from guessing. The extra draws are the
#' result's `observables` attribute and the definitions its `observable_reason`
#' attribute. If bmm's joint simulator fails, the draws are the response
#' alone and a message says so.
#'
#' A circular response error is best read through a summary of your own on
#' the absolute error, because the quantiles of a signed error are
#' symmetric about zero and say nothing:
#'
#' ```r
#' prior_check(model, formula, data, summary = function(yrep, data) {
#'   tibble::tibble(
#'     statistic = c("q50", "q90"),
#'     value = unname(stats::quantile(abs(yrep), c(0.5, 0.9)))
#'   )
#' })
#' ```
#'
#' @examples
#' \dontrun{
#' model <- bmm::mixture2p(resp_error = "y")
#' checked <- prior_check(
#'   model, recovery_formula(model), my_data,
#'   n_draws = 500, seed = 1
#' )
#' }
#'
#' # a precomputed check comparing two prior sets
#' prior_check_sdt_yn
#' summary(prior_check_sdt_yn)
#'
#' @export
prior_check <- function(model,
                        formula,
                        data,
                        prior = NULL,
                        summary = NULL,
                        n_draws = 1000,
                        range = NULL,
                        file = NULL,
                        refit = c("on_change", "never", "always"),
                        seed = NULL,
                        ...,
                        .fitter = NULL) {
  check_model(model)
  refit <- rlang::arg_match(refit)
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}."
    )
  }
  if (nrow(data) == 0L) {
    cli::cli_abort("{.arg data} must have at least one row.")
  }
  n_draws <- check_count(n_draws, "n_draws")
  if (!is.null(summary) && !is.function(summary)) {
    cli::cli_abort(
      "{.arg summary} must be a function {.code (yrep, data)} or \\
       {.code NULL}, not {.obj_type_friendly {summary}}."
    )
  }
  if (!is.null(summary) && length(formals(summary)) < 2L) {
    cli::cli_abort(
      "{.arg summary} must take two arguments, the draws and the data."
    )
  }
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L)) {
    cli::cli_abort("{.arg seed} must be a single number or {.code NULL}.")
  }
  dots <- rlang::list2(...)
  if ("sample_prior" %in% names(dots)) {
    cli::cli_abort(
      c(
        "{.arg sample_prior} cannot be passed to {.fn prior_check}.",
        i = "It is set to {.val only}: that is what makes this a prior
             check."
      )
    )
  }

  # a trial-row model with no range given is judged per simulated subject
  per_subject <- is.null(range) && is.null(summary) && is_trial_row(model)
  if (is.null(range)) range <- response_range(model, data)
  range <- as_range(range)
  summarise <- summary %||%
    default_prior_summary(if (!per_subject) range, model, formula)
  entry <- if (per_subject) trial_row_entry(model)
  rate_unit <- if (!is.null(summary)) {
    NA_character_
  } else if (!is.null(entry)) {
    "subject"
  } else {
    "cell"
  }
  sets <- prior_sets(prior)
  check_improper_priors(formula, data, model, sets)

  base <- file %||% tempfile(pattern = "bmmtools-prior-check-")
  draws <- list()
  observables <- list()
  priors <- list()
  pieces <- list()
  told_failure <- FALSE
  for (set in names(sets)) {
    fit <- prior_fit(
      set, sets[[set]], formula, data, model, base, refit, seed, dots,
      .fitter
    )
    yrep <- prior_predict_draws(
      fit, ndraws = n_draws, seed = seed, model = model
    )
    failure <- attr(yrep, "pp_simulate_error")
    if (!is.null(failure) && !told_failure) {
      told_failure <- TRUE
      cli::cli_inform(
        c(
          "bmm could not draw the observables of {.cls {class(model)[[1L]]}} \\
           jointly; the prior-predictive draws are the response alone.",
          i = "bmm said: {failure}"
        ),
        class = "bmmtools_message_pp_simulate_failed"
      )
    }
    drawn <- attr(yrep, "observables")
    attr(yrep, "pp_simulate_error") <- NULL
    attr(yrep, "observables") <- NULL
    shaped <- yrep_list(yrep, model)
    kept <- nrow(shaped[[1L]])
    if (kept < n_draws) {
      cli::cli_inform(
        "The prior set {.val {set}} has {kept} draw{?s}, fewer than the \\
         {n_draws} asked for."
      )
    }
    summarised <- if ("observables" %in% names(formals(summarise))) {
      summarise(yrep, data, observables = drawn)
    } else {
      summarise(yrep, data)
    }
    rows <- check_summary_result(summarised, set)
    if (!"response" %in% names(rows)) {
      rows$response <- if (length(shaped) == 1L) {
        names(shaped)[[1L]]
      } else {
        NA_character_
      }
    }
    rows$prior <- set
    draws[[set]] <- yrep
    if (!is.null(drawn)) observables[[set]] <- drawn
    priors[[set]] <- tryCatch(
      brms::prior_summary(fit),
      error = function(e) NULL
    )
    pieces[[set]] <- rows
  }

  new_bmmtools_prior_check(
    dplyr::bind_rows(pieces),
    sets = names(sets),
    draws = draws,
    priors = priors,
    data = data,
    model = model,
    formula = formula,
    n_draws = n_draws,
    seed = if (is.null(seed)) NA_real_ else as.double(seed),
    range = range,
    rate_unit = rate_unit,
    range_reason = if (!is.null(entry)) trial_row_reason(entry),
    observables = if (length(observables) > 0L) observables,
    observable_reason = observable_reasons(
      unlist(lapply(pieces, `[[`, "statistic"))
    ),
    files = vapply(names(sets), function(s) set_path(base, s), character(1)),
    call = match.call()
  )
}
