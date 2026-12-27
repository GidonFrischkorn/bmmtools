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
# The card's files are checked for the paths and names of this machine. On
# a hit both are deleted and the script stops.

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

machine <- c(
  normalizePath("."), normalizePath("~"), "/Users/", "/private/",
  Sys.info()[["user"]], Sys.info()[["nodename"]]
)

# The strings of `machine` found in a file. Embedded images and fonts are
# left out of a card: a short node name occurs in base64 text by chance.
machine_strings <- function(file) {
  text <- readChar(file, file.size(file), useBytes = TRUE)
  if (endsWith(file, ".html")) {
    text <- gsub("data:[^,\"'<>()]*;base64,[A-Za-z0-9+/=]*", "data:", text,
      useBytes = TRUE
    )
  }
  found <- vapply(machine, grepl, logical(1),
    x = text, fixed = TRUE, useBytes = TRUE
  )
  unique(machine[found])
}

publish_card <- function(id, folder, result) {
  stopifnot(folder %in% c("", "develop"))
  dir <- "pkgdown/assets/cards"
  if (nzchar(folder)) dir <- file.path(dir, folder)
  html <- file.path(dir, paste0(id, ".html"))
  json <- file.path(dir, paste0(id, ".json"))
  result <- rejudge_validation(result)

  written <- character()
  checked <- FALSE
  on.exit(if (!checked) unlink(written))
  # the summary first: its writer refuses an id that cannot name a card
  write_card_summary(result, json, card = id)
  written <- json
  render_card(result, html)
  written <- c(json, html)
  for (file in written) {
    found <- machine_strings(file)
    if (length(found) > 0L) {
      stop(file, " contains ", paste0("\"", found, "\"", collapse = ", "),
        "; the card's files are deleted.",
        call. = FALSE
      )
    }
  }
  checked <- TRUE
  cat(
    id, ": ", result$headline$text, "\n",
    "  ", html, " ", file.size(html), " bytes\n",
    "  ", json, " ", file.size(json), " bytes\n",
    sep = ""
  )
}

for (card in cards) publish_card(card$id, card$folder, card$result)
