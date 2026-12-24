# The density adapters, the mirror of R/adapters.R: they map one subject's
# natural-scale parameters onto d<model>()'s arguments and read the observations
# from the columns the model names; they exist for `fit_ml(method = "optim")`

# `mixture3p` and `imm` have generators but no density: `dmixture3p()` and `dimm()` take one
# location vector per call, so a density would be one call per trial inside every step of the
# optimiser; their `"stan"` route optimises bmm's own likelihood
density_classes <- function() {
  c(
    "sdt_yn", "sdt_mafc", "sdt_ranking", "ezdm", "ezdm_4par", "ddm",
    "cswald", "mixture2p", "sdm"
  )
}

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

# the optim route never runs bmm's data check, so a rule a density would paper
# over is applied here, before the first subject is fitted: raised inside the
# optimiser, a refusal would become a large finite objective
check_density_data <- function(data, model, call = rlang::caller_env()) {
  # only `sdt_ranking` has such a rule: bmm refuses `NA` counts within a row's
  # set size, while density_sdt_ranking() reads every `NA` as 0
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

# the d<model>() functions do not agree on their `log` default (FALSE for dmixture2p(), dsdm(),
# dsdt_yn(), dsdt_mafc(); TRUE for dddm(), dezdm(), dcswald()), so every adapter passes `log = TRUE`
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

# `dsdt_ranking()` refuses `NA` counts, while bmm's data check reads `NA` beyond
# a row's set size as 0, so they are read as 0 here too. `sdratio` is passed as
# the ratio, as to the generator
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

# `dezdm()` takes the summaries as two-column matrices, upper first, and leaves out the RT terms of
# a boundary whose summaries are `NA`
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

density_ddm <- function(pars, data, model) {
  resp <- model_resp_vars(model)
  bmm::dddm(
    data[[resp$rt]],
    data[[resp$response]],
    drift = pars$drift, bound = pars$bound, ndt = pars$ndt, zr = pars$zr,
    log = TRUE
  )
}

# unlike its generator, does not double `bound` for the `simple` version: `dcswald()` reads each
# version in its own parameterisation (the `simple` branch evaluates a Wald whose barrier is `bound`
# itself, the `crisk` branch splits `bound` into `bound * zr` and `bound - bound * zr`)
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

density_mixture2p <- function(pars, data, model) {
  bmm::dmixture2p(
    data[[model_resp_vars(model)$resp_error]],
    mu = pars[[location_parameter(model)]], kappa = pars$kappa,
    p_mem = pars$thetat, log = TRUE
  )
}

density_sdm <- function(pars, data, model) {
  do.call(bmm::dsdm, c(
    list(
      data[[model_resp_vars(model)$resp_error]],
      mu = pars$mu, c = pars$c, kappa = pars$kappa, log = TRUE
    ),
    sdm_options(model)
  ))
}
