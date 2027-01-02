# Stores a run_validation() result for publication: takes out what names the
# machine and the folder of the run, shortens the prior draws and writes the
# copy from which publish.R makes the card. Fits nothing.
#
# ezdm.R and mixture2p.R source this file. A run made elsewhere, such as one
# of the plans bmm checks its models with, is stored from the package root:
#   Rscript vignettes/articles/precompute/cards/store.R <run> <file> [<commit>]
# <run> is the directory of the run and <file> the .rds to write. <commit> is
# the full commit of the bmm that was run, for a development build whose
# installation did not record it.

# The paths and names of this machine in a text, and paths of others' homes
# and temporary directories
machine_strings <- function(text) {
  # JSON doubles the backslash
  paths <- c(
    normalizePath("."), normalizePath("~"), tempdir(),
    normalizePath(tempdir()), "/Users/", "/home/", "/private/",
    "/var/folders/", "/tmp/", "/Volumes/", "/mnt/", "/root/", "C:\\Users",
    "C:\\\\Users"
  )
  # whole words only: a short node name such as "Mac" is part of "Machine"
  names_here <- c(Sys.info()[["user"]], Sys.info()[["nodename"]])
  names_here <- names_here[nzchar(names_here)]
  has_path <- vapply(paths, grepl, logical(1),
    x = text, fixed = TRUE, useBytes = TRUE
  )
  has_name <- vapply(names_here, function(name) {
    word <- paste0("(?<![[:alnum:]])\\Q", name, "\\E(?![[:alnum:]])")
    grepl(word, text, perl = TRUE, useBytes = TRUE)
  }, logical(1))
  unique(c(paths[has_path], names_here[has_name]))
}

store_card_result <- function(result, file, bmm_ref = NULL) {
  # relative to the package root, so that a rerun from the root still finds
  # its fits; of a fit that lies elsewhere only the file name is kept
  root <- paste0(normalizePath("."), "/")
  relative <- function(path) {
    path <- sub(root, "", path, fixed = TRUE)
    ifelse(grepl("^(/|~|[A-Za-z]:)", path), basename(path), path)
  }

  if (!is.null(bmm_ref)) {
    recorded <- unique(stats::na.omit(result$run_info[["bmm_ref"]]))
    stopifnot(
      "<commit> is not a full commit" = grepl("^[0-9a-f]{40}$", bmm_ref),
      "the run recorded another commit" = all(recorded == bmm_ref)
    )
    result$run_info$bmm_ref <- bmm_ref
  }
  result$run_info$hostname <- NA_character_
  result$run_record$hostname <- NA_character_
  cells <- attr(result$recovery, "cells")
  cells$file <- relative(cells$file)
  attr(result$recovery, "cells") <- cells
  # a recovery grid that records its run keeps its own copy
  grid_info <- attr(result$recovery, "run_info")
  if (!is.null(grid_info)) {
    grid_info$hostname <- NA_character_
    attr(result$recovery, "run_info") <- grid_info
  }
  files <- attr(result$prior_predictive, "files")
  files[] <- relative(files)
  attr(result$prior_predictive, "files") <- files
  # the call can hold prior_check() itself, with a srcref that names the
  # folder; its name is enough
  call <- attr(result$prior_predictive, "call")
  call[[1L]] <- quote(prior_check)
  if (!is.null(call$file)) call$file <- relative(call$file)
  attr(result$prior_predictive, "call") <- call
  # The prior check keeps its draws, one data set of every trial per draw,
  # several MB. The verdict is computed from all of them already; the stored
  # copy keeps the first 50, what plot() draws by default.
  attr(result$prior_predictive, "draws") <- lapply(
    attr(result$prior_predictive, "draws"),
    function(d) {
      first <- seq_len(min(50L, nrow(d)))
      # a response of several columns has a third dimension
      if (length(dim(d)) == 3L) {
        d[first, , , drop = FALSE]
      } else {
        d[first, , drop = FALSE]
      }
    }
  )

  # a text cannot hold the zero bytes of a serialized object
  bytes <- serialize(result, NULL)
  bytes[bytes == as.raw(0L)] <- charToRaw(" ")
  found <- machine_strings(rawToChar(bytes))
  if (length(found) > 0L) {
    stop("The result still names the machine or folder: ",
      paste0("\"", found, "\"", collapse = ", "),
      call. = FALSE
    )
  }
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(result, file)
  invisible(result)
}

# run as a script, not sourced
if (sys.nframe() == 0L) {
  stopifnot(file.exists("DESCRIPTION"))
  args <- commandArgs(trailingOnly = TRUE)
  stopifnot(length(args) %in% 2:3)
  # the result's tibbles and plan print and subset with their classes
  devtools::load_all()
  store_card_result(
    readRDS(file.path(args[[1L]], "result.rds")), args[[2L]],
    bmm_ref = if (length(args) == 3L) args[[3L]]
  )
  cat(args[[2L]], file.size(args[[2L]]), "bytes\n")
}
