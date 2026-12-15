# Text that enters a stored validation result is published with the card, so
# it names a file by its base name and never by where it lives on this
# machine. A directory has no base name worth keeping (it only says whose
# machine it was), so it becomes "<path>".
#
# `dir` is the run's directory. The home and temporary directories, the
# user's name inside a path and the usual absolute prefixes of macOS, Linux
# and Windows are removed whether or not `dir` is given. A root is matched
# literally, spaces included; a prefix-only path ends at white space or a
# quote.
redact_local_paths <- function(x, dir = NULL) {
  if (length(x) == 0L) {
    return(x)
  }
  stopifnot(is.character(x))
  roots <- c(
    dir, tempdir(), path.expand("~"),
    vapply(
      c(dir, tempdir(), "~"), normalizePath, character(1),
      mustWork = FALSE, USE.NAMES = FALSE
    )
  )
  roots <- sub("[/\\\\]+$", "", roots)
  roots <- unique(roots[nchar(roots) > 1L])
  roots <- roots[order(-nchar(roots))]
  tail <- "[^[:space:]'\"`<>|]*"
  patterns <- c(
    paste0(
      "(?:", paste(
        vapply(
          roots, function(r) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", r),
          character(1)
        ),
        collapse = "|"
      ), ")", tail
    )[length(roots) > 0L],
    paste0("/(?:Users|home|private|var/folders|tmp)/", tail),
    paste0("[A-Za-z]:[\\\\/]+Users[\\\\/]", tail)
  )
  user <- Sys.info()[["user"]]
  if (!is.na(user) && nchar(user) >= 3L) {
    quoted <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", user)
    patterns <- c(
      patterns,
      paste0("(?:/[^[:space:]'\"`<>|/]+)*/", quoted, "(?:/", tail, ")?")
    )
  }
  vapply(x, function(text) {
    if (is.na(text)) {
      return(NA_character_)
    }
    for (pattern in patterns) {
      hits <- gregexpr(pattern, text, perl = TRUE)
      if (hits[[1L]][[1L]] == -1L) next
      regmatches(text, hits) <- list(vapply(
        regmatches(text, hits)[[1L]], path_base_name, character(1),
        USE.NAMES = FALSE
      ))
    }
    text
  }, character(1), USE.NAMES = FALSE)
}

# The base name of a matched path when it is a file (it has an extension),
# otherwise "<path>"; punctuation that ended the sentence stays outside it.
path_base_name <- function(path) {
  ending <- regmatches(path, regexpr("[.:,;)!?]+$", path))
  body <- sub("[.:,;)!?]+$", "", path)
  base <- sub("^.*[/\\\\]", "", body)
  kept <- if (grepl(".\\.[[:alnum:]]+$", base)) base else "<path>"
  paste0(kept, if (length(ending)) ending)
}
