# #63, item 2: per-stage gating of the headline, validation_plan(gating =).
# Nothing here fits: the plans are stand-ins and the results are
# constructed.

# gating: validation and keys ---------------------------------------------

test_that("gating is a named logical vector of known stages", {
  plan <- function(gating) {
    validation_plan(gating_model(), gating = gating, seed = 1)
  }
  expect_error(plan(c(sbc = "no")), "named logical vector")
  expect_error(plan(c(TRUE, FALSE)), "named logical vector")
  expect_error(plan(c(sbc = NA)), "named logical vector")
  expect_error(plan(c(nope = FALSE)), "names no stage")
  expect_error(plan(c(sbc = FALSE, sbc = TRUE)), "more than once")
  # a list of single logicals is the same plan as the vector
  expect_identical(
    plan(list(prior_predictive = FALSE))$hash,
    plan(c(prior_predictive = FALSE))$hash
  )
})

test_that("gating is stored as it differs from the default, outside keys", {
  plan <- validation_plan(gating_model(), seed = 1)
  expect_null(plan$gating)
  expect_false("gating" %in% names(plan))
  # the default given again is the plan without it
  same <- validation_plan(gating_model(),
    gating = c(
      sbc = TRUE, agreement = FALSE, prior_predictive = FALSE,
      identifiability = FALSE, data_requirements = FALSE
    ),
    seed = 1
  )
  expect_null(same$gating)
  expect_identical(same$hash, plan$hash)
  gated <- validation_plan(gating_model(),
    gating = c(identifiability = TRUE, sbc = TRUE, computation = FALSE),
    seed = 1
  )
  expect_identical(
    gated$gating, c(computation = FALSE, identifiability = TRUE)
  )
  expect_false(identical(gated$hash, plan$hash))
  expect_identical(all_stage_keys(gated), all_stage_keys(plan))
})

# gating: the headline -----------------------------------------------------

#' A result whose stages ran (agreement too) with these verdicts
#'
#' `stage_verdicts()` is mocked by the caller to read `result$pass_by`, so
#' the headline can be tested without any stage's data.
#' @noRd
gated_result <- function(pass_by, gating = NULL, status = list()) {
  table <- validation_stage_table()
  stages <- tibble::tibble(
    stage = table$stage, title = table$title, required = table$required,
    status = ifelse(table$built, "ok", "not built"),
    message = NA_character_
  )
  for (s in names(status)) stages$status[stages$stage == s] <- status[[s]]
  structure(
    list(
      plan = validation_plan(gating_model(), gating = gating, seed = 1),
      stages = stages, pass_by = pass_by
    ),
    class = "bmmtools_validation"
  )
}

local_verdict_mock <- function(envir = parent.frame()) {
  local_mocked_bindings(
    stage_verdicts = function(stage, result, criteria) {
      if (!stage %in% names(result$pass_by)) {
        return(NULL)
      }
      tibble::tibble(
        criterion = "a bar", value = 1, pass = result$pass_by[[stage]],
        note = NA_character_
      )
    },
    .env = envir
  )
}

all_met <- function() {
  stages <- c(
    "prior_predictive", "sbc", "recovery", "computation", "identifiability",
    "individual_differences", "data_requirements"
  )
  c(as.list(stats::setNames(rep(TRUE, length(stages)), stages)),
    agreement = NA
  )
}

test_that("by default the required stages gate but three that report", {
  local_verdict_mock()
  met <- all_met()
  reported <- c("prior_predictive", "identifiability", "data_requirements")
  expect_identical(validation_headline(gated_result(met))$state, "validated")
  for (stage in setdiff(names(met), "agreement")) {
    failing <- met
    failing[[stage]] <- FALSE
    headline <- validation_headline(gated_result(failing))
    if (stage %in% reported) {
      expect_identical(headline$state, "validated", info = stage)
    } else {
      expect_identical(headline$state, "not validated", info = stage)
      expect_identical(headline$stages, stage, info = stage)
    }
  }
  # the three fail together and the card is still validated; the plan's
  # gating makes one of them withhold it again
  failing <- met
  failing[reported] <- FALSE
  failing$agreement <- FALSE
  expect_identical(
    validation_headline(gated_result(failing))$state, "validated"
  )
  regated <- gated_result(failing, gating = c(identifiability = TRUE))
  headline <- validation_headline(regated)
  expect_identical(headline$state, "not validated")
  expect_identical(headline$stages, "identifiability")
  verdicts <- verdict_table(gated_result(met))
  expect_identical(
    verdicts$gates, verdicts$required & !verdicts$stage %in% reported
  )
})

test_that("a stage set not to gate is reported, not gated on", {
  local_verdict_mock()
  failing <- all_met()
  failing$computation <- FALSE
  failing$recovery <- NA
  ungated <- c(computation = FALSE, recovery = FALSE)
  result <- gated_result(failing, gating = ungated)
  headline <- validation_headline(result)
  expect_identical(headline$state, "validated")
  # still reported with its own verdict
  verdicts <- verdict_table(result)
  row <- verdicts[verdicts$stage == "computation", ]
  expect_false(row$pass)
  expect_false(row$gates)
  expect_true(row$required)
  expect_true(is.na(verdicts$pass[verdicts$stage == "recovery"]))
  # a gating stage still fails it
  failing$sbc <- FALSE
  headline <- validation_headline(gated_result(failing, gating = ungated))
  expect_identical(headline$stages, "sbc")
  # and an ungated required stage must still run for a complete card
  result <- gated_result(
    all_met(),
    gating = ungated, status = list(computation = "failed")
  )
  headline <- validation_headline(result)
  expect_identical(headline$state, "incomplete")
  expect_identical(headline$stages, "computation")
})

test_that("a stage set to gate that does not by default now gates", {
  local_verdict_mock()
  failing <- all_met()
  failing$agreement <- FALSE
  result <- gated_result(failing, gating = c(agreement = TRUE))
  verdicts <- verdict_table(result)
  expect_true(verdicts$gates[verdicts$stage == "agreement"])
  headline <- validation_headline(result)
  expect_identical(headline$state, "not validated")
  expect_identical(headline$stages, "agreement")
  # agreement's own verdict is never judged, which withholds the word
  open <- gated_result(all_met(), gating = c(agreement = TRUE))
  expect_identical(validation_headline(open)$state, "not judged")
})

# stored results -----------------------------------------------------------

# The two cards stored with the article were judged by the defaults of their
# day. Judged again, their verdicts are recomputed from the stored stages;
# the expected values are counted independently of bmmtools: ezdm's SD
# coverage of ndt is 53 of 60 intervals, its largest absolute mean z-score
# over the 40 fits at 100 and 300 trials 0.223 (drift), its smallest mean
# subject coverage 0.9307 (bound); mixture2p's 56 of 60 (kappa), 0.140
# (thetat) and 0.9313 (kappa); on both, 40 of the 40 fits at 100 trials and
# above have an Rhat of at most 1.05 and at most 10 divergent transitions.
stored_verdicts <- list(
  ezdm = list(
    sd_coverage = 53 / 60, z = 0.223, subject = 0.9307, headline = "validated"
  ),
  mixture2p = list(
    sd_coverage = 56 / 60, z = 0.140, subject = 0.9313,
    headline = "not validated"
  )
)

test_that("a stored card is judged again by the reference design", {
  skip_if_not_installed("SBC")
  assets <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  for (card in names(stored_verdicts)) {
    file <- file.path(assets, paste0(card, ".rds"))
    skip_if_not(file.exists(file), "the article's card assets are not here")
    result <- readRDS(file)
    want <- stored_verdicts[[card]]
    expect_null(result$plan$gating)
    expect_null(result$plan$criteria$sbc_flagged_fits_max)
    expect_null(result$plan[["reference_trials"]])
    expect_identical(resolve_reference_trials(result$plan), 100L)
    verdicts <- verdict_table(result)
    recovery <- verdicts[verdicts$stage == "recovery", ]
    expect_identical(nrow(recovery), 5L, info = card)
    expect_equal(recovery$value[[2L]], want$sd_coverage, info = card)
    expect_equal(recovery$value[[3L]], want$z, tolerance = 0.005, info = card)
    expect_equal(
      recovery$value[[4L]], want$subject,
      tolerance = 1e-4, info = card
    )
    expect_identical(recovery$value[[5L]], 10, info = card)
    expect_true(all(recovery$pass), info = card)
    computation <- verdicts[verdicts$stage == "computation", ]
    expect_identical(computation$value, 1, info = card)
    expect_true(computation$pass, info = card)
    expect_match(
      computation$note, "^40 of 40 fits at 100 trials and above pass",
      info = card
    )
    # the stages the reading does not judge report without gating
    reported <- verdicts$stage %in%
      c("prior_predictive", "identifiability", "data_requirements")
    expect_false(any(verdicts$gates[reported]), info = card)
    # the rows whose rules did not change are the stored rows: the SBC band
    # row, the population coverage row and the stages the reference design
    # does not read
    same <- c(
      "prior_predictive", "identifiability", "individual_differences",
      "data_requirements", "agreement", "model_recovery"
    )
    columns <- c("stage", "criterion", "value", "pass", "note")
    keep <- function(x) {
      x <- as.data.frame(x)
      first <- seq_len(nrow(x)) %in% match(c("sbc", "recovery"), x$stage)
      x <- x[x$stage %in% same | first, columns]
      rownames(x) <- NULL
      x
    }
    expect_identical(keep(verdicts), keep(result$verdicts), info = card)
    expect_identical(
      validation_headline(result)$state, want$headline,
      info = card
    )
  }
  # mixture2p's calibration still has a variable outside the band
  result <- readRDS(file.path(assets, "mixture2p.rds"))
  expect_identical(validation_headline(result)$stages, "sbc")
})
