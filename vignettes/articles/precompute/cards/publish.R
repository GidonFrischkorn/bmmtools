# Publishes validation cards to the package website: judges a stored
# run_validation() result with the bmmtools of the working tree and writes
# the card (.html) and its summary (.json) to pkgdown/assets/cards/, or to
# its folder develop/ for a run on a development build of bmm. The article
# vignettes/articles/cards.Rmd lists what lies there.
#
# Fits nothing. Needs jsonlite, knitr, the quarto package and the Quarto CLI.
# Run by hand from the package root, for the cards listed below:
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
# its check for paths and names of a machine is used here too
source("vignettes/articles/precompute/cards/store.R")

cards <- list(
  list(
    id = "bmmtools_ezdm", folder = "",
    result = "vignettes/articles/assets/cards/ezdm.rds"
  ),
  list(
    id = "bmmtools_mixture2p", folder = "",
    result = "vignettes/articles/assets/cards/mixture2p.rds"
  ),
  list(
    id = "mixture2p", folder = "develop",
    result = "vignettes/articles/assets/cards/develop/mixture2p.rds"
  )
)
# The cards of bmm's other plans. Their stored results take 14 MB together and
# are not in git: they lie in an ignored folder of the machine that stored
# them, and elsewhere the published card stays as it is.
development <- c(
  "ezcdm", "ezdm_3par", "ezdm_4par", "imm", "m3_cs", "m3_ss", "mixture3p",
  "mpt", "psychometric_function", "sdm_laplace", "sdm_vonmises", "sdt_mafc",
  "sdt_ranking", "sdt_rating", "sdt_yn"
)
cards <- c(cards, lapply(development, function(id) {
  list(
    id = id, folder = "develop",
    result = file.path(
      "vignettes/articles/precompute/fits/cards/develop", paste0(id, ".rds")
    )
  )
}))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0L) {
  stopifnot(length(args) %in% 2:3, file.exists(args[[2L]]))
  cards <- list(list(
    id = args[[1L]], result = args[[2L]],
    folder = if (length(args) == 3L) args[[3L]] else ""
  ))
}

# The paths and names found in a file. Embedded images and fonts are left out
# of a card: a short name occurs in base64 text by chance.
machine_strings_in <- function(file) {
  text <- readChar(file, file.size(file), useBytes = TRUE)
  if (endsWith(file, ".html")) {
    text <- gsub("data:[^,\"'<>()[:space:]]*;base64,[A-Za-z0-9+/=]*", "data:",
      text,
      useBytes = TRUE
    )
  }
  machine_strings(text)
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
    found <- machine_strings_in(staged[[i]])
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

for (card in cards) {
  if (file.exists(card$result)) {
    publish_card(card$id, card$folder, card$result)
  } else {
    message(card$id, ": not published, no stored result at ", card$result)
  }
}
