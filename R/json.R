# What the JSON writers share: the check of the file to write, the values
# JSON can hold, the versions and run record of a run, and the call that
# writes. Each writer owns its own blocks and its own schema_version.

# Both writers take one `.json` file and refuse anything else with the same
# words
check_json_path <- function(path, call = rlang::caller_env()) {
  single <- is.character(path) && length(path) == 1L
  if (!single || is.na(path) || !grepl("\\.json$", path)) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    found <- if (single && !is.na(path)) {
      cli::format_inline("{.file {path}}")
    } else {
      cli::format_inline("{.obj_type_friendly {path}}")
    }
    cli::cli_abort(
      "{.arg path} must be a single file path ending in {.file .json}, \\
       not {found}.",
      call = call
    )
  }
  invisible(NULL)
}

# A data frame with the values JSON can hold: times as ISO 8601 in UTC,
# non-finite numbers as NA, factors as strings
json_frame <- function(rows) {
  rows <- as.data.frame(rows)
  for (column in names(rows)) {
    x <- rows[[column]]
    if (inherits(x, "POSIXt")) {
      rows[[column]] <- format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    } else if (is.double(x)) {
      x[!is.finite(x)] <- NA_real_
      rows[[column]] <- x
    } else if (is.factor(x)) {
      rows[[column]] <- as.character(x)
    }
  }
  rows
}

# The rows of a data frame as a list of objects of scalars; no frame is no
# rows
json_rows <- function(rows) {
  if (is.null(rows)) {
    return(list())
  }
  rows <- json_frame(rows)
  lapply(seq_len(nrow(rows)), function(i) {
    lapply(rows[i, , drop = FALSE], function(x) x[[1L]])
  })
}

# A table by column: an array per column, so that row i of the table is
# element i of each array, also for a table of one row
json_columns <- function(rows) {
  lapply(json_frame(rows), I)
}

# One number for a scalar field of the schema: NA when absent or not finite
json_number <- function(x) {
  if (length(x) == 0L || !is.finite(x[[1L]])) {
    return(NA_real_)
  }
  as.double(x[[1L]])
}

# The versions a run recorded, read from its start row (or its first); a run
# stored before the run record held the model's metadata and bmm's commit
# has none of them, and those are NA
run_versions <- function(info) {
  info <- as.data.frame(info)
  first <- info[match("start", info$when, nomatch = 1L), , drop = FALSE]
  vapply(
    c(
      "model_version", "bmm_version", "bmm_ref", "bmmtools_version",
      "contract_version", "prior_set_version"
    ),
    function(column) {
      if (column %in% names(first)) {
        string_or_na(first[[column]])
      } else {
        NA_character_
      }
    },
    character(1)
  )
}

# The version of the model a result is about: the one its run recorded, or, for
# a run made before runs recorded it, the one in the model itself
run_model_version <- function(result) {
  if ("model_version" %in% names(result$run_info)) {
    run_versions(result$run_info)[["model_version"]]
  } else {
    string_or_na(metadata_from_fields(result$plan$model)$version)
  }
}

# An allowlist, so that a column added to run_info() later (one that names
# the machine, say) is not published until it is added here
run_record_rows <- function(info) {
  published <- c(
    "when", "timestamp", "seconds", "r_version", "platform", "cores",
    "cpu_model", "memory_gb", "bmm_version", "bmm_ref", "brms_version",
    "cmdstanr_version", "posterior_version", "bmmtools_version",
    "cmdstan_version", "backend", "workers", "model_version",
    "contract_version", "prior_set_version"
  )
  info <- as.data.frame(info)
  json_rows(info[intersect(published, names(info))])
}

# Every array of a schema is a list or wrapped in I(): with auto_unbox, a
# vector of length one would be a scalar in one file and an array in another
write_json_file <- function(x, path, digits, pretty) {
  json <- jsonlite::toJSON(
    x,
    auto_unbox = TRUE, null = "null", na = "null", digits = digits,
    pretty = pretty
  )
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(as.character(json)), path, useBytes = TRUE)
  invisible(path)
}
