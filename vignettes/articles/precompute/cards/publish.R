# Publishes validation cards to the package website: judges a stored
# run_validation() result with the bmmtools of the working tree and writes
# the card (.html) and its summary (.json) to pkgdown/assets/cards/, or to
# its folder develop/ for a run on a development build of bmm. The article
# vignettes/articles/cards.Rmd lists what lies there.
#
# Fits nothing. Needs jsonlite, knitr, ggplot2, the quarto package and the
# Quarto CLI. Run by hand from the package root, for the cards listed below:
#   Rscript vignettes/articles/precompute/cards/publish.R
# or for one other stored result:
#   Rscript <this script> <id> <result> [develop]
#
# The two files of a card are made in a temporary directory and checked there
# for paths and names of a machine. They are copied to the website only when
# both pass. Each card is published or not on its own, and one that is not
# leaves an earlier publication of it as it was.

stopifnot(file.exists("DESCRIPTION"))
devtools::load_all()

cards <- list(
  list(
    id = "bmmtools_ezdm", folder = "",
    result = "vignettes/articles/assets/cards/ezdm.rds"
  ),
  list(
    id = "bmmtools_mixture2p", folder = "",
    result = "vignettes/articles/assets/cards/mixture2p.rds"
  )
)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0L) {
  stopifnot(length(args) %in% 2:3)
  cards <- list(list(
    id = args[[1L]], result = args[[2L]],
    folder = if (length(args) == 3L) args[[3L]] else ""
  ))
}

# paths of this machine and of others' homes and temporary directories; JSON
# doubles the backslash
paths <- c(
  normalizePath("."), normalizePath("~"), tempdir(), normalizePath(tempdir()),
  "/Users/", "/home/", "/private/", "/var/folders/", "/tmp/", "/Volumes/",
  "/mnt/", "/root/", "C:\\Users",
  "C:\\\\Users"
)
# whole words only: a short node name such as "Mac" is part of "Machine"
names_here <- c(Sys.info()[["user"]], Sys.info()[["nodename"]])
names_here <- names_here[nzchar(names_here)]

# The paths and names found in a file. Embedded images and fonts are left out
# of a card: a short name occurs in base64 text by chance.
machine_strings <- function(file) {
  text <- readChar(file, file.size(file), useBytes = TRUE)
  if (endsWith(file, ".html")) {
    text <- gsub("data:[^,\"'<>()[:space:]]*;base64,[A-Za-z0-9+/=]*", "data:",
      text,
      useBytes = TRUE
    )
  }
  has_path <- vapply(paths, grepl, logical(1),
    x = text, fixed = TRUE, useBytes = TRUE
  )
  has_name <- vapply(names_here, function(name) {
    word <- paste0("(?<![[:alnum:]])\\Q", name, "\\E(?![[:alnum:]])")
    grepl(word, text, perl = TRUE, useBytes = TRUE)
  }, logical(1))
  unique(c(paths[has_path], names_here[has_name]))
}

# A development build of bmm has a recorded commit or a fourth version
# component; its cards lie apart from those of released builds.
check_folder <- function(folder, run_info) {
  version <- as.character(run_info[["bmm_version"]])
  development <- any(!is.na(run_info[["bmm_ref"]])) ||
    any(lengths(strsplit(version, "[.-]")) >= 4L)
  if (development && !nzchar(folder)) {
    stop("The result was run on a development build of bmm (", version[[1L]],
      "): publish it with the folder \"develop\".",
      call. = FALSE
    )
  }
  if (!development && nzchar(folder)) {
    stop("The result was run on a released bmm (", version[[1L]],
      "): publish it without the folder \"develop\".",
      call. = FALSE
    )
  }
}

publish_card <- function(id, folder, result) {
  stopifnot(folder %in% c("", "develop"))
  dir <- "pkgdown/assets/cards"
  if (nzchar(folder)) dir <- file.path(dir, folder)
  targets <- file.path(dir, paste0(id, c(".html", ".json")))
  result <- rejudge_validation(result)
  check_folder(folder, result$run_info)

  staging <- tempfile("publish-card-")
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE))
  staged <- file.path(staging, basename(targets))
  # the summary first: its writer refuses an id that cannot name a card
  write_card_summary(result, staged[[2L]], card = id)
  render_card(result, staged[[1L]])
  for (i in seq_along(staged)) {
    found <- machine_strings(staged[[i]])
    if (length(found) > 0L) {
      stop(targets[[i]], " would contain ",
        paste0("\"", found, "\"", collapse = ", "),
        "; this card is not published.",
        call. = FALSE
      )
    }
  }

  # an earlier publication is kept aside until both files are in place
  existed <- file.exists(targets)
  backup <- file.path(staging, paste0("old-", basename(targets)))
  stopifnot(file.copy(targets[existed], backup[existed]))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!all(file.copy(staged, targets, overwrite = TRUE))) {
    unlink(targets[!existed])
    file.copy(backup[existed], targets[existed], overwrite = TRUE)
    stop("Could not copy the card's files to ", dir, ".", call. = FALSE)
  }
  cat(
    id, ": ", result$headline$text, "\n",
    paste0("  ", targets, " ", file.size(targets), " bytes\n"),
    sep = ""
  )
}

for (card in cards) publish_card(card$id, card$folder, card$result)
