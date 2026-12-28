# The fields of a plan's reference that a card and its JSON print, as both
# print them: text, a date as its day (in UTC), local paths redacted. A field
# the reference lacks is empty.
published_reference <- function(reference) {
  fields <- c("source", "package", "version", "call", "date")
  lapply(stats::setNames(nm = fields), function(field) {
    value <- reference[[field]]
    value <- if (inherits(value, c("Date", "POSIXt"))) {
      format(value, "%Y-%m-%d", tz = "UTC")
    } else {
      as.character(value)
    }
    redact_local_paths(value)
  })
}

# Text a validation result stores is published with its card, so a message
# names a file by its base name ("<path>" for a directory) and never says where
# it lies. A path whose name holds spaces is only matched whole under `dir`, the
# temporary and the home directory; elsewhere a file name may hold two spaces.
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
  # a root is absolute: a relative `dir` would match words
  roots <- unique(roots[grepl("^(/|[A-Za-z]:)", roots) & nchar(roots) > 1L])
  roots <- roots[order(-nchar(roots))]
  sep <- "[/\\\\]"
  word <- "[^/\\\\\\s'\"`<>|]+"
  plain <- "[^/\\\\\\s'\"`<>|.:,;]+"
  # directories, then the file: its name may hold spaces if it ends in an
  # extension after at most two words without dots
  below <- paste0(
    "(?:", word, "(?: ", word, ")*", sep, ")*",
    "(?:", plain, "(?: ", plain, "){0,1} ", word, "\\.[[:alnum:]]+|", word, ")"
  )
  after_word <- "(?<![[:alnum:]._:-])"
  patterns <- c(
    paste0(after_word, "[A-Za-z]:", sep, "+Users", sep, below),
    if (length(roots) > 0L) {
      paste0(
        after_word, "(?:", paste0("\\Q", roots, "\\E", collapse = "|"), ")",
        "(?:", sep, below, ")?(?![[:alnum:]_])"
      )
    },
    paste0(after_word, "/(?:Users|home|private|var/folders|tmp)/", below),
    paste0("(?<![[:alnum:]._:/-])~/", below)
  )
  user <- Sys.info()[["user"]]
  if (!is.na(user) && nchar(user) >= 3L) {
    # An account on a web site often has the user's name, so an address is
    # passed over whole. A file address, one without a host (`scheme:///`) and
    # a drive (`D://`) are local. A comma, semicolon or bracket ends the
    # address: a path may follow it.
    address <- paste0(
      "(?<![[:alnum:]+.-])(?!(?i:file):)[[:alpha:]][[:alnum:]+.-]+://(?!/)",
      "[^\\s'\"`<>|,;()]*(*SKIP)(*FAIL)"
    )
    patterns <- c(patterns, paste0(
      address, "|", after_word, "(?:/", word, ")*?/\\Q", user, "\\E",
      "(?=[/\\s'\"`<>|)]|[.,;:!?]*(?:\\s|$))(?:/", below, ")?"
    ))
  }
  vapply(x, function(text) {
    if (is.na(text)) {
      return(NA_character_)
    }
    for (pattern in patterns) {
      hits <- gregexpr(pattern, text, perl = TRUE)
      if (hits[[1L]][[1L]] == -1L) next
      regmatches(text, hits) <- list(vapply(
        regmatches(text, hits)[[1L]], function(path) {
          ending <- regmatches(path, regexpr("[.,;:)!?]+$", path))
          body <- sub("[.,;:)!?]+$", "", path)
          line <- regmatches(body, regexpr("(:[0-9]+)+$", body))
          body <- sub("(:[0-9]+)+$", "", body)
          base <- sub("^.*[/\\\\]", "", body)
          if (!grepl(".\\.[[:alnum:]]+$", base)) base <- "<path>"
          paste0(base, line, ending)
        }, character(1),
        USE.NAMES = FALSE
      ))
    }
    text
  }, character(1), USE.NAMES = FALSE)
}
