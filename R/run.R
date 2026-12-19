# brms's own `file =` cache sees only the Stan code, the Stan data and the algorithm. Cells that
# share a design row differ in `seed`, and sometimes in `iter`, `warmup`, `control` or `init`,
# which it misses; these arguments enter the key.
cache_key_args <- function() {
  c(
    "seed", "chains", "iter", "warmup", "thin", "control", "init",
    "backend", "sample_prior", "algorithm", "stanvars"
  )
}

cache_paths <- function(file) {
  bad <- !is.character(file) || length(file) != 1L || is.na(file) ||
    !nzchar(file)
  if (bad) {
    cli::cli_abort(
      "{.arg file} must be a single path, not {.obj_type_friendly {file}}."
    )
  }
  stem <- sub("\\.rds$", "", file)
  list(
    rds = paste0(stem, ".rds"),
    key = paste0(stem, ".key"),
    meta = paste0(stem, ".meta.rds")
  )
}

# fit time describes the run, not the fit, and `rng_seeded` follows from `seed`, which is already
# keyed; a new key component would refit every cached fit. NA when the meta file or the field is
# missing.
write_cache_meta <- function(path, seconds, rng_seeded) {
  meta <- list(
    seconds = as.double(seconds),
    fitted_at = Sys.time(),
    bmmtools_version = bmmtools_version(),
    rng_seeded = rng_seeded
  )
  write_atomic(path, function(tmp) saveRDS(meta, tmp))
  meta
}

read_cache_meta <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }
  tryCatch(readRDS(path), error = function(e) NULL)
}

read_cache_seconds <- function(meta) {
  seconds <- meta$seconds
  if (!is.numeric(seconds) || length(seconds) != 1L) {
    return(NA_real_)
  }
  as.double(seconds)
}

read_cache_rng_seeded <- function(meta) {
  seeded <- meta$rng_seeded
  if (!is.logical(seeded) || length(seeded) != 1L) {
    return(NA)
  }
  seeded
}

# NA is brms's own default and means "draw one", so it seeds nothing, as NULL does
fit_rng_seed <- function(seed, call = rlang::caller_env()) {
  if (is.null(seed) || (length(seed) == 1L && is.na(seed))) {
    return(NULL)
  }
  limit <- .Machine$integer.max
  if (is.numeric(seed) && any(abs(seed) > limit, na.rm = TRUE)) {
    value <- seed[!is.na(seed) & abs(seed) > limit][[1L]]
    cli::cli_abort(
      c(
        "{.arg seed} must lie between {.val {-limit}} and {.val {limit}}, \\
         not {format(value, scientific = FALSE)}.",
        i = "R's random number generator takes no seed whose \\
             absolute value exceeds {.code .Machine$integer.max}."
      ),
      seed = value,
      call = call
    )
  }
  seed
}

# R's generator takes a seed's integer part, so a fraction would be dropped in
# silence; `arg` names where the seed came from
check_whole_seed <- function(seed, arg, call = rlang::caller_env()) {
  fraction <- seed[is.finite(seed) & seed != round(seed)]
  if (length(fraction) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must hold whole numbers, not \\
         {format(fraction[[1L]], scientific = FALSE)}.",
        i = "R's random number generator would drop the fraction."
      ),
      call = call
    )
  }
  invisible(seed)
}

# a formula carries its environment, so `rlang::hash()` of a `bmmformula` differs between R
# sessions; deparsing keeps what the formula says and drops where it was made
formula_key <- function(x) {
  if (inherits(x, "formula")) {
    return(paste(deparse(x, width.cutoff = 500L), collapse = ""))
  }
  if (is.list(x)) {
    out <- lapply(unclass(x), formula_key)
    attributes(out) <- NULL
    names(out) <- names(x)
    return(out)
  }
  x
}

# `init` is often a closure, which hashes differently in every environment it is built in, so a grid
# loop that builds one per cell would refit every cell; its formals and body determine the starting
# values, so they enter the key
function_key <- function(x) {
  if (is.function(x)) {
    return(paste(deparse(x, width.cutoff = 500L), collapse = "\n"))
  }
  x
}

package_version_string <- function(pkg) {
  if (rlang::is_installed(pkg)) {
    as.character(utils::packageVersion(pkg))
  } else {
    "not installed"
  }
}

# a function of its own so that a test can answer both ways without uninstalling anything
cmdstanr_available <- function() {
  requireNamespace("cmdstanr", quietly = TRUE)
}

# resolved as bmm resolves it: `bmm()` takes the `brms.backend` option, else sets "cmdstanr" when
# cmdstanr is installed, else leaves brms its default, rstan
resolve_backend <- function(backend) {
  backend <- backend %||% getOption("brms.backend")
  if (!is.null(backend)) {
    return(as.character(backend)[[1L]])
  }
  if (cmdstanr_available()) "cmdstanr" else "rstan"
}

# the backend compiles and samples, and a new CmdStan can change the draws; only the backend in use
# enters the key, so upgrading the other one does not invalidate a grid
backend_version_string <- function(backend) {
  backend <- resolve_backend(backend)
  if (identical(backend, "cmdstanr")) {
    cmdstan <- "cmdstan not found"
    if (rlang::is_installed("cmdstanr")) {
      cmdstan <- tryCatch(
        as.character(cmdstanr::cmdstan_version()),
        error = function(e) "cmdstan not found"
      )
    }
    return(paste("cmdstanr", package_version_string("cmdstanr"), cmdstan))
  }
  if (identical(backend, "rstan")) {
    return(paste("rstan", package_version_string("rstan")))
  }
  backend
}

fit_versions <- function(backend = NULL) {
  c(
    bmm = package_version_string("bmm"),
    brms = package_version_string("brms"),
    toolchain = backend_version_string(backend)
  )
}

cache_key <- function(formula, data, model, prior, dots) {
  sampler <- lapply(cache_key_args(), function(arg) dots[[arg]])
  names(sampler) <- cache_key_args()
  # `[<-` with list(), not `$<-`: assigning NULL would drop the element
  sampler["init"] <- list(function_key(sampler$init))
  # `draws` is to a Laplace or variational fit what `iter` is to sampling.
  # It enters only when given: a component added unconditionally would
  # differ from every key file written before it existed and refit every
  # cached sampling fit for a change that never touched it.
  if (!is.null(dots$draws)) sampler$draws <- dots$draws
  parts <- c(
    list(
      formula = formula_key(formula),
      data = data,
      model = model,
      prior = prior
    ),
    sampler,
    as.list(fit_versions(dots$backend))
  )
  components <- vapply(parts, rlang::hash, character(1))
  list(components = components, key = rlang::hash(components))
}

# a process killed inside `saveRDS()` would otherwise leave a truncated `.rds` under the final name,
# which `refit = "never"` would then try to read
write_atomic <- function(path, writer) {
  tmp <- tempfile(
    pattern = paste0(".", basename(path), "."),
    tmpdir = dirname(path)
  )
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writer(tmp)
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Could not write {.file {path}}.")
  }
  invisible(path)
}

write_cache_key <- function(path, key) {
  lines <- c(
    paste0(names(key$components), "=", key$components),
    paste0("key=", key$key)
  )
  write_atomic(path, function(tmp) writeLines(lines, tmp))
}

read_cache_key <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }
  lines <- readLines(path, warn = FALSE)
  lines <- lines[grepl("=", lines, fixed = TRUE)]
  if (length(lines) == 0L) {
    return(NULL)
  }
  name <- sub("=.*$", "", lines)
  value <- sub("^[^=]*=", "", lines)
  is_key <- name == "key"
  components <- value[!is_key]
  names(components) <- name[!is_key]
  list(
    components = components,
    key = if (any(is_key)) value[is_key][[1L]] else NA_character_
  )
}

changed_components <- function(old, new) {
  all_names <- union(names(old$components), names(new$components))
  changed <- vapply(all_names, function(name) {
    !identical(
      unname(old$components[name]),
      unname(new$components[name])
    )
  }, logical(1))
  all_names[changed]
}

# brms's `file` cannot reach `...`, because `fit_cached()` has a formal of that name; its two
# companions can, and are refused here
check_no_brms_cache_args <- function(dots, call = rlang::caller_env()) {
  clash <- intersect(names(dots), c("file_refit", "file_compress"))
  if (length(clash) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {clash}} cannot be passed through {.fn fit_cached}.",
        i = "There is one cache, keyed on everything that determines the \\
             fit; use {.arg file} and {.arg refit} of {.fn fit_cached}."
      ),
      call = call
    )
  }
  invisible(NULL)
}

cache_inform <- function(..., .envir = rlang::caller_env()) {
  cli::cli_inform(c(...), class = "bmmtools_cache_message", .envir = .envir)
}

cache_lookup <- function(paths, key, refit) {
  cached <- file.exists(paths$rds)
  old_key <- if (cached) read_cache_key(paths$key) else NULL
  changed <- character()
  if (!is.null(old_key)) {
    changed <- changed_components(old_key, key)
  }
  matches <- cached && !is.null(old_key) && length(changed) == 0L
  reuse <- switch(refit,
    always = FALSE,
    never = cached,
    on_change = matches
  )
  list(reuse = reuse, cached = cached, old_key = old_key, changed = changed)
}

cache_read <- function(paths, key, lookup, call = rlang::caller_env()) {
  if (is.null(lookup$old_key)) {
    cli::cli_warn(c(
      "Reusing {.file {paths$rds}} although no cache key was recorded.",
      i = "{.code refit = \"never\"} keeps whatever is cached."
    ))
  } else if (length(lookup$changed) > 0L) {
    cli::cli_warn(c(
      "Reusing {.file {paths$rds}} although {.val {lookup$changed}} \\
       changed.",
      i = "{.code refit = \"never\"} keeps whatever is cached."
    ))
  } else {
    cache_inform("Reusing cached fit {.file {paths$rds}}.")
  }
  fit <- tryCatch(
    readRDS(paths$rds),
    error = function(e) {
      cli::cli_abort(
        c(
          "The cached fit {.file {paths$rds}} could not be read.",
          i = "It may be truncated; delete it or use \\
               {.code refit = \"always\"}."
        ),
        parent = e,
        call = call
      )
    }
  )
  meta <- read_cache_meta(paths$meta)
  attr(fit, "bmmtools_cache") <- list(
    file = paths$rds, key = key$key, reused = TRUE,
    seconds = read_cache_seconds(meta),
    rng_seeded = read_cache_rng_seeded(meta)
  )
  fit
}

cache_announce <- function(paths, lookup, refit) {
  if (lookup$cached && refit == "on_change") {
    if (is.null(lookup$old_key)) {
      cache_inform("Refitting {.file {paths$rds}}: no cache key recorded.")
    } else {
      cache_inform(
        "Refitting {.file {paths$rds}}: {.val {lookup$changed}} changed."
      )
    }
  } else {
    cache_inform("Fitting {.file {paths$rds}}.")
  }
  invisible(NULL)
}

#' Fit a bmm model once and reuse it while nothing has changed
#'
#' A cache for the fits a recovery study produces. brms's own `file`
#' argument reuses a saved fit when the Stan code, the Stan data and the
#' algorithm are unchanged, and does not look at the seed, the number of
#' chains or iterations, the warmup, thinning, `control`, `init` or the
#' backend (measured on brms 2.23.0). In a simulation grid the cells that
#' share a design differ in exactly those, so `fit_cached()` keys on all
#' of them, and on the formula, data, model, prior, the installed
#' versions of bmm and brms and the Stan toolchain of the backend in use,
#' and records each component's hash next to the fit so that a mismatch
#' is reported by name. Without a `backend`, the backend in use is the
#' one bmm picks: the `brms.backend` option if set, otherwise cmdstanr if
#' it is installed, otherwise rstan.
#'
#' @param formula,data,model,prior Passed to the fitter as they are; the
#'   formula enters the key deparsed, so the environment it was built in
#'   does not matter.
#' @param file Path of the cache file. `.rds` is appended when the path
#'   has no extension; the key is written next to it as `<file>.key`. The
#'   directory is created before fitting, so an unwritable path fails
#'   before any sampling.
#' @param refit `"on_change"` (the default) fits when nothing is cached or
#'   when any key component changed; `"never"` returns whatever is cached
#'   and warns if it is stale; `"always"` fits and overwrites.
#' @param ... Passed to the fitter. `seed`, `chains`, `iter`, `warmup`,
#'   `thin`, `control`, `init`, `backend`, `sample_prior`, `algorithm`
#'   and `stanvars` enter the key, and so does `draws` (the number of
#'   draws of a Laplace or variational fit) when it is given; anything
#'   else (`cores`, `refresh`, `silent`, ...) changes how the fit is run,
#'   not what it is, and does not. An `init` given as a function enters
#'   the key by its text, so a
#'   closure built afresh in every iteration of a loop still matches.
#'   brms's `file_refit` and `file_compress` are refused: there is one
#'   cache, not two. The fitter runs under `seed`, see "Seed" below.
#' @param .fitter The fitting function, `bmm::bmm()` by default. Tests
#'   inject a stand-in so that no model is compiled.
#'
#' @return The fit, with an attribute `bmmtools_cache`: a list of
#'   `file`, `key`, `reused`, `seconds`, the wall time the fit took
#'   when it was run, which is the first fit's time when this call reused
#'   one and `NA` for a fit cached before bmmtools recorded it, and
#'   `rng_seeded`, whether the fit ran under a seed (`NA` for a fit cached
#'   before bmmtools recorded it; see "Seed").
#'
#' @details
#' The fit and the key are each written to a temporary name and renamed
#' into place, so an interrupted write never leaves a truncated file
#' under the final name; the key is written after the fit. A cached fit
#' that cannot be read is reported as such rather than as a parse error.
#'
#' How long the fit took is written to `<file>.meta.rds`, beside the fit
#' and outside the key. It is deliberately not a key component: a
#' component that changes with every run would differ from every stored
#' key and refit everything a resumed study had already fitted.
#'
#' @section Seed:
#' A `seed` reaches the sampler and also R's random number generator:
#' the fitter is called under `withr::with_seed(seed)`, because bmm draws
#' the initial values of every chain from R's generator inside the fit.
#' The same `seed` therefore gives the same initial values and the same
#' draws, and the caller's random number stream is left as it was. This
#' was measured with both backends, each of which calls bmm's
#' initial-value function in the R session before it starts the chains
#' (with brms's `future = TRUE` each chain calls it inside its own
#' future instead, which was not measured): with cmdstanr on an `ezdm`
#' cell with 1 or 4 `cores`, and with rstan
#' 2.32.7 and cmdstanr 0.9.0 on a `mixture2p` fit (10 subjects of 30
#' trials, 2 chains of 600 iterations, `cores = 2`) in two fresh R
#' sessions (without the seeded fitter, the two rstan runs differed in
#' initial values and draws). Without a `seed` (or with `NA`) nothing is
#' seeded and the initial values are drawn from the caller's stream.
#' A `seed` larger than `.Machine$integer.max` in absolute value is
#' refused with an error when the fit is run, because R's generator
#' takes no larger seed; a fit already cached under such a seed is still
#' read back.
#' Three things the seed does not fix: within-chain threading through
#' `brms::threading()` with its default `static = FALSE`, whose chains
#' differ between runs once the data are split into more than one
#' partial sum (`static = TRUE` repeats); the caller's `RNGkind()`, which
#' `withr::with_seed()` keeps, so a fit inside a future with
#' `future.seed = TRUE` (L'Ecuyer-CMRG) draws other initial values than
#' the same fit run sequentially under the default kind (the cells
#' [recovery_grid()] sends to `workers` are fitted under the kinds of the
#' session that sent them, so they are not affected); and the random
#' number arithmetic of another platform or R version.
#'
#' Fits cached before bmmtools seeded the initial values (0.3.0 and
#' earlier) still match their key and are read back as they were; the
#' attribute's `rng_seeded` is `NA` for them, and `TRUE` or `FALSE` for a
#' fit run since. Only the cache's meta file and this attribute record
#' it: grid sidecars, [recovery_grid()] results and [run_validation()]
#' records do not, so a grid resumed over fits cached by 0.3.0 or
#' earlier mixes fits drawn both ways and its result cannot say which.
#'
#' @examples
#' \dontrun{
#' fit <- fit_cached(
#'   bmm::bmf(kappa ~ 1 + (1 | id), thetat ~ 1 + (1 | id)),
#'   data, bmm::mixture2p(resp_error = "y"),
#'   file = "fits/cell-01", seed = 1, chains = 4, iter = 2000
#' )
#' attr(fit, "bmmtools_cache")$reused
#' }
#'
#' @export
fit_cached <- function(formula,
                       data,
                       model,
                       file,
                       prior = NULL,
                       refit = c("on_change", "never", "always"),
                       ...,
                       .fitter = NULL) {
  refit <- rlang::arg_match(refit)
  dots <- rlang::list2(...)
  check_no_brms_cache_args(dots)
  fitter <- .fitter
  if (!is.null(fitter) && !is.function(fitter)) {
    cli::cli_abort(
      "{.arg .fitter} must be a function, not {.obj_type_friendly {fitter}}."
    )
  }

  paths <- cache_paths(file)
  key <- cache_key(formula, data, model, prior, dots)
  lookup <- cache_lookup(paths, key, refit)
  if (lookup$reuse) {
    return(cache_read(paths, key, lookup))
  }
  # checked after the lookup, so a fit cached under a seed R cannot take
  # (cmdstanr can) is still read back, and before anything is written
  rng_seed <- fit_rng_seed(dots[["seed"]])

  cache_announce(paths, lookup, refit)
  dir.create(dirname(paths$rds), recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dirname(paths$rds))) {
    cli::cli_abort("Could not create the directory for {.file {paths$rds}}.")
  }

  if (is.null(fitter)) {
    rlang::check_installed("bmm", "to fit a model.")
    fitter <- bmm::bmm
  }
  # only the fitter call runs under the seed: bmm draws the initial values
  # from R's generator inside it, and the caller's stream is restored
  # afterwards
  started <- Sys.time()
  fit <- with_seed_if(rng_seed, rlang::exec(
    fitter,
    formula = formula, data = data, model = model, prior = prior, !!!dots
  ))
  seconds <- as.double(difftime(Sys.time(), started, units = "secs"))

  write_atomic(paths$rds, function(tmp) saveRDS(fit, tmp))
  meta <- write_cache_meta(paths$meta, seconds, !is.null(rng_seed))
  write_cache_key(paths$key, key)
  attr(fit, "bmmtools_cache") <- list(
    file = paths$rds, key = key$key, reused = FALSE, seconds = meta$seconds,
    rng_seeded = meta$rng_seeded
  )
  fit
}
