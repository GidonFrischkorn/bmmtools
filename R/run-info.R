# the sources are `/proc/cpuinfo` (Linux) and sysctl (macOS); any other platform, or an unreadable
# source, gives NA
cpu_model_string <- function(sysname = Sys.info()[["sysname"]]) {
  out <- tryCatch(
    {
      if (identical(sysname, "Linux")) {
        lines <- readLines("/proc/cpuinfo", warn = FALSE)
        hit <- grep("^model name\\s*:", lines, value = TRUE)
        if (length(hit) == 0L) {
          NA_character_
        } else {
          trimws(sub("^model name\\s*:", "", hit[[1L]]))
        }
      } else if (identical(sysname, "Darwin")) {
        system2(
          "sysctl", c("-n", "machdep.cpu.brand_string"),
          stdout = TRUE, stderr = FALSE
        )
      } else {
        NA_character_
      }
    },
    error = function(e) NA_character_,
    warning = function(w) NA_character_
  )
  if (length(out) != 1L || is.na(out) || !nzchar(trimws(out))) {
    return(NA_character_)
  }
  trimws(out)
}

# the sources are `/proc/meminfo` (Linux) and sysctl (macOS); any other platform, or an unreadable
# source, gives NA
total_memory_gb <- function(sysname = Sys.info()[["sysname"]]) {
  bytes <- tryCatch(
    {
      if (identical(sysname, "Linux")) {
        lines <- readLines("/proc/meminfo", warn = FALSE)
        hit <- grep("^MemTotal:", lines, value = TRUE)
        if (length(hit) == 0L) {
          NA_real_
        } else {
          as.numeric(regmatches(hit, regexpr("[0-9]+", hit))[[1L]]) * 1024
        }
      } else if (identical(sysname, "Darwin")) {
        out <- system2(
          "sysctl", c("-n", "hw.memsize"),
          stdout = TRUE, stderr = FALSE
        )
        as.numeric(trimws(out))
      } else {
        NA_real_
      }
    },
    error = function(e) NA_real_,
    warning = function(w) NA_real_
  )
  if (length(bytes) != 1L || is.na(bytes)) NA_real_ else bytes / 1024^3
}

# the 1-minute load average from `/proc/loadavg` (Linux) or `sysctl -n
# vm.loadavg` (macOS); a function of its own so that a test can stand in for the
# machine. An unreadable source, as in a sandbox, gives NA without a warning
machine_load <- function(sysname = Sys.info()[["sysname"]],
                         loadavg = "/proc/loadavg") {
  text <- tryCatch(
    {
      if (identical(sysname, "Linux")) {
        readLines(loadavg, n = 1L, warn = FALSE)
      } else if (identical(sysname, "Darwin")) {
        system2("sysctl", c("-n", "vm.loadavg"), stdout = TRUE, stderr = FALSE)
      } else {
        NA_character_
      }
    },
    error = function(e) NA_character_,
    warning = function(w) NA_character_
  )
  first_load_field(text)
}

# `/proc/loadavg` reads "0.52 0.48 0.40 1/123 4567" and `vm.loadavg` reads
# "{ 0.52 0.48 0.40 }": the 1-minute average is the first number in either
first_load_field <- function(text) {
  if (!is.character(text) || length(text) < 1L || is.na(text[[1L]])) {
    return(NA_real_)
  }
  fields <- strsplit(trimws(gsub("[{}]", " ", text[[1L]])), "\\s+")[[1L]]
  # a blank read splits into no field at all
  value <- suppressWarnings(as.double(fields[1L]))
  if (length(value) != 1L || !is.finite(value)) NA_real_ else value
}

cmdstan_version_string <- function(installed = NULL) {
  installed <- installed %||% rlang::is_installed("cmdstanr")
  if (!isTRUE(installed)) {
    return(NA_character_)
  }
  tryCatch(
    as.character(cmdstanr::cmdstan_version()),
    error = function(e) NA_character_
  )
}

# The commit a package was built from, which remotes and pak record as
# `RemoteSha` when they install from GitHub; NA for a CRAN or local build and
# for a package that is not installed
remote_sha <- function(pkg, lib = NULL) {
  sha <- tryCatch(
    suppressWarnings(
      utils::packageDescription(pkg, lib.loc = lib, fields = "RemoteSha")
    ),
    error = function(e) NA_character_
  )
  if (length(sha) != 1L || is.na(sha) || !nzchar(sha)) {
    return(NA_character_)
  }
  as.character(sha)
}

#' The machine and package versions this session runs on
#'
#' One row, meant for the runtime table of a study's parameter-recovery
#' page: what ran the fits, not what they estimated. Never errors --- a
#' source it cannot read (no `/proc/cpuinfo`, no CmdStan installation,
#' `cmdstanr` not installed) degrades to `NA` rather than stopping the
#' call, because a runtime record is exactly the thing wanted after a run
#' that partly failed.
#'
#' @return A one-row tibble: `r_version`, `platform`, `hostname`, `cores`
#'   ([parallel::detectCores()]), `cpu_model`, `memory_gb`, the installed
#'   versions of bmm, brms, cmdstanr, posterior and bmmtools (`bmm_version`
#'   and the others), `bmm_ref` (the commit bmm was installed from, when it
#'   was installed from GitHub with remotes or pak, otherwise `NA`),
#'   `cmdstan_version` (from `cmdstanr::cmdstan_version()` when cmdstanr
#'   is installed and does not error), and `timestamp`.
#'
#' @examples
#' run_info()
#'
#' @export
run_info <- function() {
  sys <- Sys.info()
  hostname <- tryCatch(
    unname(sys[["nodename"]]),
    error = function(e) NA_character_
  )
  cores <- tryCatch(
    as.integer(parallel::detectCores()),
    error = function(e) NA_integer_
  )
  tibble::tibble(
    r_version = as.character(getRversion()),
    platform = R.version$platform,
    hostname = if (length(hostname) == 1L) hostname else NA_character_,
    cores = if (length(cores) == 1L) cores else NA_integer_,
    cpu_model = cpu_model_string(sys[["sysname"]]),
    memory_gb = total_memory_gb(sys[["sysname"]]),
    bmm_version = package_version_string("bmm"),
    bmm_ref = remote_sha("bmm"),
    brms_version = package_version_string("brms"),
    cmdstanr_version = package_version_string("cmdstanr"),
    posterior_version = package_version_string("posterior"),
    bmmtools_version = package_version_string("bmmtools"),
    cmdstan_version = cmdstan_version_string(),
    timestamp = Sys.time()
  )
}
