# Gating on the card: a stage that does not gate is said to be reported
# without gating, by default or as the plan says, and an SBC tolerance is
# stated with its count. The results are the article's stored cards, made
# before either field existed, so they also show that such a result still
# renders.

skip_gating_card <- function() {
  skip_on_cran()
  skip_if_not_installed("quarto")
  skip_if(is.null(quarto::quarto_path()), "the Quarto CLI is not installed")
}

#' A stored card result, or a skip
#' @noRd
stored_card <- function(name) {
  file <- test_path(
    "..", "..", "vignettes", "articles", "assets", "cards",
    paste0(name, ".rds")
  )
  skip_if_not(file.exists(file), "the article's card assets are not here")
  readRDS(file)
}

#' Render a result to a card in a temporary directory; its visible text
#' @noRd
render_gating_card <- function(result, envir = parent.frame()) {
  out <- file.path(withr::local_tempdir(.local_envir = envir), "card.html")
  render_card(result, out)
  list(out = out, text = card_visible_text(out))
}

test_that("a stored card renders as before, with nothing about gating", {
  skip_gating_card()
  result <- stored_card("ezdm")
  card <- render_gating_card(result)
  expect_match(card$text, result$headline$text, fixed = TRUE)
  expect_match(
    card$text, "The word validated means every required stage below met",
    fixed = TRUE
  )
  expect_no_match(card$text, "without gating", fixed = TRUE)
  expect_no_match(card$text, "fits flagged", fixed = TRUE)
  expect_no_match(card$text, "lets a share", fixed = TRUE)
  # a card that never chose a source says which one its checks read
  expect_match(
    card$text,
    paste(
      "The per-fit checks read SBC's statistics, which join a fit's chains",
      "into one sequence"
    ),
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(card$out, result), character())
})

test_that("the card names the per-chain source after the tolerance", {
  skip_gating_card()
  result <- stored_card("ezdm")
  result$plan$criteria$sbc_flagged_fits_max <- 0.05
  result$plan$criteria$sbc_diagnostics_source <- "chains"
  result$verdicts <- verdict_table(result)
  result$headline <- validation_headline(result)
  card <- render_gating_card(result)
  tolerance <- regexpr(
    "The criterion lets a share of the calibration's fits fail", card$text,
    fixed = TRUE
  )
  source <- regexpr(
    paste(
      "The per-fit checks read each fit's chains: the largest Rhat and the",
      "smallest tail ESS over the ranked variables."
    ),
    card$text,
    fixed = TRUE
  )
  expect_gt(tolerance, 0)
  expect_gt(source, tolerance)
  expect_no_match(card$text, "read SBC's statistics", fixed = TRUE)
  # the stored calibration has no per-chain values, and says so
  expect_match(card$text, "no per-chain diagnostics; rerun its stage",
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(card$out, result), character())
})

test_that("the card names the ungated stages and states the tolerance", {
  skip_gating_card()
  result <- stored_card("ezdm")
  # judged again under the defaults of today, as a new run would be, with
  # the computation stage also set not to gate, and failing: every recovery
  # fit's largest Rhat is set above 1.05
  result$plan$gating <- c(computation = FALSE)
  result$reference_trials <- resolve_reference_trials(result$plan)
  cells <- attr(result$recovery, "cells")
  cells$max_rhat <- rep(1.2, nrow(cells))
  attr(result$recovery, "cells") <- cells
  result$verdicts <- verdict_table(result)
  result$headline <- validation_headline(result)
  result$numbers <- card_numbers(result)
  computation <- result$verdicts[result$verdicts$stage == "computation", ]
  expect_false(computation$pass)
  # ezdm's stored calibration has 4 fits above Rhat 1.05 and 2 below the
  # rank ESS ratio, 5 fits in all, so the default 0.05 of its 100 fits passes
  sbc <- result$verdicts[result$verdicts$stage == "sbc", ]
  expect_identical(sbc$note[[2L]], paste(
    "5 of 100 fits flagged; the criterion allows up to 0.05 (5 of 100)"
  ))
  expect_true(all(sbc$pass))
  expect_match(result$headline$text, "^validated at plan ")
  card <- render_gating_card(result)
  expect_match(card$text, result$headline$text, fixed = TRUE)
  expect_match(
    card$text,
    "The word validated means every stage below that gates the headline met",
    fixed = TRUE
  )
  expect_match(
    card$text,
    paste(
      "Reported without gating the headline, by default: Prior predictive,",
      "Identifiability, Data requirements."
    ),
    fixed = TRUE
  )
  expect_match(
    card$text,
    "Reported without gating the headline, as the plan says: Computation.",
    fixed = TRUE
  )
  # in each stage's own section, with its reason
  sections <- c(
    "Prior predictive" = "by default", Identifiability = "by default",
    "Data requirements" = "by default", Computation = "as the plan says"
  )
  for (title in names(sections)) {
    expect_match(
      card$text,
      paste0(
        " ", title, " Reported without gating the headline, ",
        sections[[title]], "."
      ),
      fixed = TRUE, info = title
    )
  }
  expect_no_match(card$text, "Recovery Reported without", fixed = TRUE)
  # the failing computation verdict is still printed as not met, the only
  # one on the card
  expect_match(card$text, "reported, not judged\\s+0\\s+not met")
  expect_identical(lengths(gregexpr("not met", card$text, fixed = TRUE)), 1L)
  expect_match(
    card$text, "Reference design 100 trials and more (the grid's second",
    fixed = TRUE
  )
  expect_match(
    card$text,
    paste(
      "The criterion lets a share of the calibration's fits fail a convergence",
      "check"
    ),
    fixed = TRUE
  )
  expect_match(
    card$text,
    "Here: 5 of 100 fits flagged; the criterion allows up to 0.05 (5 of 100).",
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(card$out, result), character())
})

test_that("the card prints the plan's reference design and its reason", {
  skip_gating_card()
  result <- stored_card("mixture2p")
  result$plan$reference_trials <- 300L
  result$plan$reference_trials_reason <- "The plan's own reason."
  result$reference_trials <- resolve_reference_trials(result$plan)
  result$verdicts <- verdict_table(result)
  result$headline <- validation_headline(result)
  card <- render_gating_card(result)
  expect_match(
    card$text, "Reference design 300 trials and more (The plan's own reason.)",
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(card$out, result), character())
})

test_that("a stage gating although not required is named", {
  skip_gating_card()
  result <- stored_card("mixture2p")
  # the stored card has no reference, so agreement is not applicable and
  # is not named; make it look run, with its verdict never judged
  result$plan$gating <- c(agreement = TRUE)
  result$stages$status[result$stages$stage == "agreement"] <- "ok"
  result$stages$seconds[result$stages$stage == "agreement"] <- 0
  result$agreement <- data.frame(term = "kappa", bias = 0.01)
  result$verdicts <- verdict_table(result)
  result$headline <- validation_headline(result)
  card <- render_gating_card(result)
  expect_match(
    card$text,
    "Gating the headline although not required, as the plan says: Agreement.",
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(card$out, result), character())
})
