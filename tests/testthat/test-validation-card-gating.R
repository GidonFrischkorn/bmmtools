# Gating on the card: a stage that does not gate is said to be reported without
# counting for the verdict, by default or as the plan says, and an SBC tolerance
# is stated with its count. The results are the article's stored cards, made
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

test_that("a result stored before gating and short labels renders", {
  skip_gating_card()
  result <- stored_card("ezdm")
  card <- render_gating_card(result)
  expect_match(card$text, result$headline$text, fixed = TRUE)
  expect_match(
    card$text,
    "Validated means that every required check met the criterion printed",
    fixed = TRUE
  )
  expect_no_match(card$text, "without counting", fixed = TRUE)
  # its verdicts have no short form, so the table prints the sentences, and no
  # column says what is needed
  expect_false("label" %in% names(result$verdicts))
  computation <- card_part(card$out, "computation")
  sentence <- result$verdicts$criterion[result$verdicts$stage == "computation"]
  expect_match(
    computation$text,
    paste("Criterion Result Verdict", sentence, "0.85 Not passed"),
    fixed = TRUE
  )
  expect_no_match(computation$text, "Needed", fixed = TRUE)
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
    "Validated means that every check that counts for the verdict met",
    fixed = TRUE
  )
  expect_match(
    card$text,
    paste(
      "Reported without counting for the verdict, by default: Prior",
      "predictive check, Identifiability, Data requirements."
    ),
    fixed = TRUE
  )
  expect_match(
    card$text,
    "Reported without counting for the verdict, as the plan says: Computation.",
    fixed = TRUE
  )
  # in each check's own fold, with its reason
  reasons <- c(
    prior_predictive = "by default", identifiability = "by default",
    data_requirements = "by default", computation = "as the plan says"
  )
  for (stage in names(reasons)) {
    expect_match(
      card_part(card$out, stage)$text,
      paste0(
        "Reported without counting for the verdict, ", reasons[[stage]], "."
      ),
      fixed = TRUE, info = stage
    )
  }
  expect_no_match(
    card_part(card$out, "recovery")$text, "without counting",
    fixed = TRUE
  )
  # the failing computation verdict is still printed as not met, the only
  # one on the card
  expect_match(
    card_part(card$out, "computation")$text,
    "0% at least 95% Not passed .* reported, not judged value 0; not met"
  )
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
    card_part(card$out, "sbc")$text,
    paste(
      "Fits with a failed convergence check 5 of 100 fits flagged; the",
      "criterion allows up to 0.05 (5 of 100) 5% at most 5% Passed"
    ),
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
    paste(
      "Counting for the verdict although not required, as the plan says:",
      "Agreement."
    ),
    fixed = TRUE
  )
  expect_match(
    card_part(card$out, "agreement")$text,
    "Counts for the verdict although not required, as the plan says.",
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(card$out, result), character())
})
