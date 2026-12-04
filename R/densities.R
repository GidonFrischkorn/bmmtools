# The density adapters.
#
# The mirror of R/adapters.R. Where a generator adapter maps one subject's
# natural-scale parameters onto r<model>()'s argument names, a density
# adapter maps the same parameters onto d<model>()'s, and reads the
# observations out of the columns the model names. Column names come from
# the model object, never from literals, exactly as in the generator table.
#
# These exist only for `fit_ml(method = "optim")`. Decision 34 keeps the
# Stan route free of any per-model code --- it optimises bmm's own generated
# likelihood --- but the optim route has to know the likelihood in R, so it
# is capped at the models of density_classes() (seven in 0.2.0) for
# decision 13's own reason: a general package cannot re-implement every
# model it validates.
#
# Two things measured 2026-09-17 before this file was written
# (local/dev/sim/ml-optim-probe.R):
#
# 1. The d<model>() functions do NOT agree on their `log` default ---
#    dmixture2p(), dsdm(), dsdt_yn() and dsdt_mafc() default to FALSE while
#    dddm(), dezdm() and (added 2026-09-17) dcswald() default to TRUE. Every
#    adapter passes log = TRUE explicitly; relying on the default would
#    silently sum probabilities for four of the seven.
# 2. sdt_yn and sdt_mafc were missing from CRAN bmm 1.3.2 and arrived on
#    bmm's develop branch one model at a time. CRAN 1.4.1, the minimum since
#    bmmtools 0.3.0, exports both densities; their tests still guard per
#    model with skip_if_no_bmm_model(), because a develop build can lag.

#' The models `fit_ml(method = "optim")` has a density for
#'
#' The seven of 0.2.0, `sdt_ranking` and the four-parameter `ezdm`
#' (Milestone 13). `mixture3p`
#' and `imm` have generators but no
#' density here: `dmixture3p()` and `dimm()` take one location vector per
#' call, so a density would be one call per trial inside every step of the
#' optimiser; their `"stan"` route optimises bmm's own likelihood.
#'
#' @noRd
density_classes <- function() {
  c(
    "sdt_yn", "sdt_mafc", "sdt_ranking", "ezdm", "ezdm_4par", "ddm",
    "cswald", "mixture2p", "sdm"
  )
}

#' Look a density adapter up by the model's class
#'
#' `NULL` when the model has none, as for [generator_for()].
#'
#' @param model A `bmmodel`.
#'
#' @return A function of `(pars, data, model)` returning a vector of log
#'   densities, or `NULL`.
#' @noRd
density_for <- function(model) {
  switch(adapter_name(model),
    sdt_yn = density_sdt_yn,
    sdt_mafc = density_sdt_mafc,
    sdt_ranking = density_sdt_ranking,
    ezdm = density_ezdm,
    ezdm_4par = density_ezdm_4par,
    ddm = density_ddm,
    cswald = density_cswald,
    mixture2p = density_mixture2p,
    sdm = density_sdm,
    NULL
  )
}

#' Refuse data the Stan route would refuse, where a density cannot tell
#'
#' A density adapter reads the data as bmm's data check leaves them, but
#' the optim route never runs that check, and a density that quietly
#' reads a value bmm refuses fits data the Stan route would not. So the
#' few rules a density would otherwise paper over are applied here, once,
#' before the first subject is fitted --- raised inside the optimiser they
#' would become a large finite objective and a subject that failed to
#' converge for a reason that is about the data.
#'
#' Only `sdt_ranking` has such a rule. bmm reads `NA` counts as 0 beyond a
#' row's set size and refuses them within it (`check_data.sdt_ranking()`,
#' measured 2026-10-25 on CRAN bmm 1.4.1 with the mock backend, for `m` as
#' a number and as a column); [density_sdt_ranking()] has to read every
#' `NA` as 0, so the refusal is made here. A missing rank column, or a
#' missing column that `m` names, is refused first, by name, as bmm does.
#'
#' @param data The data `fit_ml()` was given.
#' @param model A `bmmodel`.
#' @param call The calling environment, for error messages.
#'
#' @return `data`, invisibly.
#' @noRd
check_density_data <- function(data, model, call = rlang::caller_env()) {
  if (!identical(adapter_name(model), "sdt_ranking")) {
    return(invisible(data))
  }
  vars <- model_other_vars(model)
  response <- unname(model_resp_vars(model)$response)
  absent <- setdiff(c(response, if (is.character(vars$m)) vars$m), names(data))
  if (length(absent) > 0L) {
    cli::cli_abort(
      c(
        "{.arg data} has no column{?s} {.val {absent}}.",
        i = "The model reads its rank counts, and {.arg m} when it names \\
             a column, from {.arg data}; bmm refuses such data too."
      ),
      call = call
    )
  }
  counts <- as.matrix(as.data.frame(data)[response])
  m <- if (is.character(vars$m)) data[[vars$m]] else vars$m
  # `m` has one value per row, and col() compares it row by row
  within <- is.na(counts) & col(counts) <= m
  bad <- which(rowSums(within, na.rm = TRUE) > 0)
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Rank counts must not be {.code NA} within a row's set size.",
        x = "Not so in row{?s} {as.character(bad)} of {.arg data}.",
        i = "bmm reads {.code NA} as 0 only in rank columns beyond a \\
             row's {.arg m}, and refuses the data otherwise; \\
             {.code method = \"optim\"} does the same."
      ),
      call = call
    )
  }
  invisible(data)
}

#' Yes/no signal detection: one row per stimulus class
#' @noRd
density_sdt_yn <- function(pars, data, model) {
  info <- model_metadata(model)
  vars <- info$other_vars
  rlang::exec(
    bmm_fun("dsdt_yn"),
    data[[info$resp_vars$response]],
    data[[vars$n_trials]],
    data[[vars$stimulus]],
    d = pars$d, !!!sdt_location(pars), sdratio = pars$sdratio,
    dist = vars$dist, log = TRUE
  )
}

#' m-alternative forced choice: one row of correct counts
#' @noRd
density_sdt_mafc <- function(pars, data, model) {
  info <- model_metadata(model)
  vars <- info$other_vars
  bmm_fun("dsdt_mafc")(
    data[[info$resp_vars$response]],
    data[[vars$n_trials]],
    m = vars$m, d = pars$d,
    dist = vars$dist, log = TRUE
  )
}

#' Ranking: one row of rank counts
#'
#' `dsdt_ranking()` refuses `NA` counts, while bmm's data check reads `NA`
#' beyond a row's set size as 0, so they are read as 0 here too. An `NA`
#' within the set size never reaches this far: bmm refuses it, and so does
#' [check_density_data()] before the first subject is fitted. `m` comes
#' from its column when the model names one (D101); `sdratio` is passed as
#' the ratio, as to the generator ([ranking_sdratio()]).
#' @noRd
density_sdt_ranking <- function(pars, data, model) {
  info <- model_metadata(model)
  vars <- info$other_vars
  counts <- as.matrix(as.data.frame(data)[unname(info$resp_vars$response)])
  counts[is.na(counts)] <- 0
  m <- if (is.character(vars$m)) data[[vars$m]] else vars$m
  bmm::dsdt_ranking(
    counts,
    m = m, d = pars$d, sdratio = ranking_sdratio(pars), dist = vars$dist,
    log = TRUE
  )
}

#' EZ diffusion: one row of summary statistics
#' @noRd
density_ezdm <- function(pars, data, model) {
  info <- model_metadata(model)
  resp <- info$resp_vars
  bmm::dezdm(
    data[[resp$mean_rt]],
    data[[resp$var_rt]],
    data[[resp$n_upper]],
    data[[info$other_vars$n_trials]],
    drift = pars$drift, bound = pars$bound, ndt = pars$ndt, s = pars$s,
    log = TRUE
  )
}

#' Four-parameter EZ diffusion: one row of per-boundary summaries
#'
#' `dezdm()` takes the summaries as two-column matrices, upper first, and
#' leaves out the RT terms of a boundary whose summaries are `NA` (bmm
#' #430, measured 2026-10-25 on CRAN bmm 1.4.1).
#' @noRd
density_ezdm_4par <- function(pars, data, model) {
  columns <- ezdm_4par_columns(model)
  bmm::dezdm(
    as.matrix(data[unname(columns[c("mean_rt_upper", "mean_rt_lower")])]),
    as.matrix(data[unname(columns[c("var_rt_upper", "var_rt_lower")])]),
    data[[columns[["n_upper"]]]],
    data[[model_other_vars(model)$n_trials]],
    drift = pars$drift, bound = pars$bound, ndt = pars$ndt, zr = pars$zr,
    s = pars$s, version = "4par", log = TRUE
  )
}

#' Diffusion decision model: one row per trial
#' @noRd
density_ddm <- function(pars, data, model) {
  resp <- model_resp_vars(model)
  bmm::dddm(
    data[[resp$rt]],
    data[[resp$response]],
    drift = pars$drift, bound = pars$bound, ndt = pars$ndt, zr = pars$zr,
    log = TRUE
  )
}

#' Censored-shifted Wald: one row per trial
#'
#' Unlike its generator, this adapter does **not** double `bound` for the
#' `simple` version. `dcswald()` reads each version in that version's own
#' parameterisation --- measured 2026-09-17 in bmm's `.dcswald()`: the
#' `simple` branch evaluates a Wald whose barrier is `bound` itself, while
#' the `crisk` branch splits `bound` into `bound * zr` and
#' `bound - bound * zr`. So the density takes the model's parameters as
#' they are, and only [generate_cswald()] has to convert them into the
#' diffusion's.
#'
#' `dcswald()` errors rather than returning `-Inf` when any `rt <= ndt`
#' (measured 2026-09-17). [ml_optim_one()] evaluates the objective once
#' outside its guard, so a start value whose `ndt` sits above the fastest
#' response time stops the fit with bmm's own message instead of steering
#' away from it; inside the optimisation the guard turns it into a large
#' finite number, as it does any density that fails at an extreme.
#' @noRd
density_cswald <- function(pars, data, model) {
  resp <- model_resp_vars(model)
  args <- list(
    rt = data[[resp$rt]],
    response = data[[resp$response]],
    drift = pars$drift,
    bound = pars$bound,
    ndt = pars$ndt,
    zr = pars$zr %||% 0.5,
    s = pars$s %||% 1,
    version = if (inherits(model, "cswald_crisk")) "crisk" else "simple",
    log = TRUE
  )
  if (!is.null(pars$sndt)) {
    args$sndt <- pars$sndt
  }
  do.call(bmm::dcswald, args)
}

#' Two-parameter mixture model: one response error per trial
#' @noRd
density_mixture2p <- function(pars, data, model) {
  bmm::dmixture2p(
    data[[model_resp_vars(model)$resp_error]],
    mu = pars[[location_parameter(model)]], kappa = pars$kappa,
    p_mem = pars$thetat, log = TRUE
  )
}

#' Signal discrimination model: one response error per trial
#' @noRd
density_sdm <- function(pars, data, model) {
  do.call(bmm::dsdm, c(
    list(
      data[[model_resp_vars(model)$resp_error]],
      mu = pars$mu, c = pars$c, kappa = pars$kappa, log = TRUE
    ),
    sdm_options(model)
  ))
}
