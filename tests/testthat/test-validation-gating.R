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
    gating = c(sbc = TRUE, agreement = FALSE), seed = 1
  )
  expect_null(same$gating)
  expect_identical(same$hash, plan$hash)
  gated <- validation_plan(gating_model(),
    gating = c(data_requirements = FALSE, sbc = TRUE, prior_predictive = FALSE),
    seed = 1
  )
  expect_identical(
    gated$gating, c(prior_predictive = FALSE, data_requirements = FALSE)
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

test_that("by default every required stage gates, agreement does not", {
  local_verdict_mock()
  met <- all_met()
  expect_identical(validation_headline(gated_result(met))$state, "validated")
  for (stage in setdiff(names(met), "agreement")) {
    failing <- met
    failing[[stage]] <- FALSE
    headline <- validation_headline(gated_result(failing))
    expect_identical(headline$state, "not validated")
    expect_identical(headline$stages, stage)
  }
  failing <- met
  failing$agreement <- FALSE
  expect_identical(
    validation_headline(gated_result(failing))$state, "validated"
  )
  verdicts <- verdict_table(gated_result(met))
  expect_identical(verdicts$gates, verdicts$required)
})

test_that("a stage set not to gate is reported, not gated on", {
  local_verdict_mock()
  failing <- all_met()
  failing$prior_predictive <- FALSE
  failing$data_requirements <- NA
  ungated <- c(prior_predictive = FALSE, data_requirements = FALSE)
  result <- gated_result(failing, gating = ungated)
  headline <- validation_headline(result)
  expect_identical(headline$state, "validated")
  # still reported with its own verdict
  verdicts <- verdict_table(result)
  row <- verdicts[verdicts$stage == "prior_predictive", ]
  expect_false(row$pass)
  expect_false(row$gates)
  expect_true(row$required)
  expect_true(is.na(verdicts$pass[verdicts$stage == "data_requirements"]))
  # a gating stage still fails it
  failing$sbc <- FALSE
  headline <- validation_headline(gated_result(failing, gating = ungated))
  expect_identical(headline$stages, "sbc")
  # and an ungated required stage must still run for a complete card
  result <- gated_result(
    all_met(),
    gating = ungated, status = list(prior_predictive = "failed")
  )
  headline <- validation_headline(result)
  expect_identical(headline$state, "incomplete")
  expect_identical(headline$stages, "prior_predictive")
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

test_that("a stored card without the new fields judges as it did", {
  skip_if_not_installed("SBC")
  assets <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  files <- Sys.glob(file.path(assets, "*.rds"))
  skip_if(length(files) == 0L, "the article's card assets are not here")
  for (file in files) {
    result <- readRDS(file)
    expect_null(result$plan$gating)
    expect_null(result$plan$criteria$sbc_flagged_fits_max)
    expect_null(result$plan$criteria$sbc_diagnostics_source)
    verdicts <- verdict_table(result)
    stored <- as.data.frame(result$verdicts)
    now <- as.data.frame(verdicts)[names(stored)]
    # the SBC checks row now names whose Rhat and ESS it read, and nothing
    # else in the table changes
    named <- ", from SBC's Rhat and ESS of each fit's draws taken as one chain)"
    expect_identical(sum(grepl(named, now$criterion, fixed = TRUE)), 1L)
    now$criterion <- sub(named, ")", now$criterion, fixed = TRUE)
    # the posterior checks exist now: their row, not built in a stored card,
    # states what they report instead of "not defined yet"
    at <- now$stage == "posterior_checks"
    expect_identical(stored$criterion[at], "not defined yet")
    expect_match(now$criterion[at], "^reported, not judged: largest share")
    now$criterion[at] <- stored$criterion[at]
    expect_identical(now, stored, info = basename(file))
    expect_identical(verdicts$gates, verdicts$required)
    expect_identical(validation_headline(result), result$headline)
  }
})
