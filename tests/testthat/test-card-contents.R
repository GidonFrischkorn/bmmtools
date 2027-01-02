# What render_card() hands its template beside the result: the checks, the
# sentence under the verdict, the criteria in short, the calibration's curves.
# Quarto is replaced, so these tests need its R package and not the CLI.

skip_card_contents <- function() {
  skip_validation_run()
  skip_if_not_installed("quarto")
}

# One run of the small plan for the file; every test changes a copy
contents_run <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      cache <<- mock_validation(
        small_validation_plan(), withr::local_tempdir(),
        validation_mock_fitter()
      )
    }
    cache
  }
})

# The run with verdicts set by hand. Four of its checks count: the calibration,
# the recovery, the computation and the correlations. All pass but the first
# criterion of each stage in `missed`, whose value prints as given, and of each
# in `open`, which was not judged for the reason given. The stages in `absent`
# have the status given and no result.
judged_run <- function(missed = character(), open = character(),
                       absent = character(), gating = NULL) {
  result <- contents_run()
  rows <- result$verdicts
  stages <- result$stages
  reported <- c("agreement", "model_recovery", "posterior_checks")
  judged <- !rows$stage %in% reported
  rows$pass[rows$status == "ok" & judged] <- TRUE
  rows$note <- NA_character_
  first <- function(stage) match(stage, rows$stage)
  rows$pass[first(names(missed))] <- FALSE
  rows$shown[first(names(missed))] <- missed
  rows$pass[first(names(open))] <- NA
  rows$note[first(names(open))] <- open
  gone <- rows$stage %in% names(absent)
  rows$status[gone] <- absent[rows$stage[gone]]
  rows$pass[gone] <- NA
  at <- match(names(absent), stages$stage)
  stages$status[at] <- absent
  result[names(absent)] <- NULL
  result$numbers$value[result$numbers$metric == "outside_band"] <- 0
  for (stage in names(gating)) {
    rows$gates[rows$stage == stage] <- gating[[stage]]
  }
  result$plan$gating <- gating
  counts <- rows$gates & rows$status == "ok" & rows$stage != "run_record"
  missed <- unique(rows$stage[counts & rows$pass %in% FALSE])
  open <- unique(rows$stage[counts & is.na(rows$pass)])
  result$headline <- if (length(absent) > 0L) {
    list(state = "incomplete", stages = names(absent))
  } else if (length(missed) > 0L) {
    list(state = "not validated", stages = missed)
  } else if (length(open) > 0L) {
    list(state = "not judged", stages = open)
  } else {
    list(state = "validated", stages = character())
  }
  result$headline$text <- "the stored headline"
  result$verdicts <- rows
  result$stages <- stages
  result
}

# The run with the headline run_validation() writes when the numbers or verdicts
# could not be computed from the stages, or not compared with an earlier run
undone_run <- function(message) {
  result <- judged_run()
  result$headline <- list(
    state = "incomplete", stages = character(),
    text = paste("incomplete (no verdicts:", message, ")")
  )
  result
}

test_that("the sentence under the verdict says what the headline rests on", {
  skip_card_contents()
  fewer <- "not judged: fewer than 10 replications"
  none <- c(
    sbc = FALSE, recovery = FALSE, computation = FALSE,
    individual_differences = FALSE
  )
  cases <- list(
    "all passed" = list(
      judged_run(), "All 4 checks that count for the verdict were passed."
    ),
    "one missed" = list(
      judged_run(missed = c(recovery = "60%")),
      paste(
        "1 of 4 checks that count for the verdict was not passed: Parameter",
        "recovery (intervals that contain the true value: population means,",
        "60%, needed: not reliably below 95%). The other 3 were passed."
      )
    ),
    "two missed" = list(
      judged_run(missed = c(recovery = "60%", computation = "50%")),
      paste(
        "2 of 4 checks that count for the verdict were not passed: Parameter",
        "recovery (intervals that contain the true value: population means,",
        "60%) and Computation (fits within the Rhat and divergence limits (20",
        "trials and more): 50%). The other 2 were passed."
      )
    ),
    "all missed" = list(
      judged_run(missed = c(
        sbc = "1 of 4", recovery = "60%", computation = "50%",
        individual_differences = "0%"
      )),
      paste(
        "All 4 checks that count for the verdict were not passed:",
        "Simulation-based calibration (parameters outside the expected range:",
        "1 of 4), Parameter recovery (intervals that contain the true value:",
        "population means, 60%), Computation (fits within the Rhat and",
        "divergence limits (20 trials and more): 50%) and Individual",
        "differences (intervals that contain the true value: correlations, 0%)."
      )
    ),
    "one missed and one not judged" = list(
      judged_run(
        missed = c(computation = "50%"), open = c(recovery = fewer)
      ),
      paste(
        "1 of 4 checks that count for the verdict was not passed: Computation",
        "(fits within the Rhat and divergence limits (20 trials and more):",
        "50%, needed: at least 95%). Of the others, 2 were passed and 1 could",
        "not be judged."
      )
    ),
    "not judged" = list(
      judged_run(open = c(recovery = fewer)),
      paste(
        "1 of 4 checks that count for the verdict could not be judged:",
        "Parameter recovery (fewer than 10 replications). The other 3 were",
        "passed."
      )
    ),
    "a check without a criterion counts" = list(
      judged_run(gating = c(posterior_checks = TRUE)),
      paste(
        "1 of 5 checks that count for the verdict could not be judged:",
        "Posterior checks (it has no criterion of its own). The other 4 were",
        "passed."
      )
    ),
    "one stage without a result" = list(
      judged_run(absent = c(sbc = "stale")),
      paste(
        "No verdict yet: 1 required check has no result for this plan. Stale:",
        "Simulation-based calibration."
      )
    ),
    # a failed stage is named before those skipped because of it
    "several stages without a result" = list(
      judged_run(absent = c(
        prior_predictive = "excluded", computation = "skipped",
        recovery = "failed", identifiability = "skipped",
        individual_differences = "skipped"
      )),
      paste(
        "No verdict yet: 5 required checks have no result for this plan.",
        "Failed: Parameter recovery. Skipped: Computation, Identifiability and",
        "Individual differences. Excluded: Prior predictive check."
      )
    ),
    # every stage ran, and what is read off them failed
    "nothing to judge by" = list(
      undone_run("`x` must be a number.\n(not text)"),
      "No verdict yet: `x` must be a number.\n(not text)."
    ),
    "nothing to judge by, in a sentence" = list(
      undone_run("The table has no rows."),
      "No verdict yet: The table has no rows."
    ),
    "one check counts" = list(
      judged_run(gating = replace(none, "recovery", TRUE)),
      "The one check that counts for the verdict was passed."
    ),
    "no check counts" = list(
      judged_run(gating = none),
      "Under this plan no check counts for the verdict."
    )
  )
  for (case in names(cases)) {
    expect_identical(
      card_given(cases[[case]][[1L]])$card$lead, cases[[case]][[2L]],
      info = case
    )
  }
})

test_that("a missed calibration names its parameters under the verdict", {
  skip_card_contents()
  result <- judged_run(missed = c(sbc = "1 of 4"))
  outside <- function(variables) {
    at <- result$numbers$metric == "outside_band"
    result$numbers$value[at] <- result$numbers$term[at] %in% variables
    result$verdicts$note[match("sbc", result$verdicts$stage)] <- paste(
      variables,
      collapse = ", "
    )
    card_given(result)$card
  }
  lead <- function(named) {
    paste0(
      "1 of 4 checks that count for the verdict was not passed: Simulation-",
      "based calibration (outside the expected range: ", named, "). The other ",
      "3 were passed."
    )
  }
  card <- outside("sd_id__kappa_Intercept")
  expect_identical(card$lead, lead("kappa, between-subject SD"))
  # beside its criterion too, in place of the draw's name
  expect_identical(
    card$criteria$note[match("sbc", card$criteria$stage)],
    "kappa, between-subject SD"
  )
  # of many, the first two and how many more
  ranked <- result$numbers$term[result$numbers$metric == "outside_band"]
  expect_gt(length(ranked), 3L)
  card <- outside(ranked)
  words <- card$variables$text[match(ranked[1:2], card$variables$variable)]
  expect_identical(
    card$lead,
    lead(paste0(
      words[[1L]], "; ", words[[2L]], "; ", length(ranked) - 2L, " more"
    ))
  )
})

test_that("a rank of one subject is named by its subject", {
  skip_card_contents()
  result <- contents_run()
  at <- which(result$numbers$metric == "outside_band")
  result$numbers$term[at[1:3]] <- c(
    "r_id__kappa[1,Intercept]", "r_id__kappa[12,Intercept]",
    "cor_id__kappa_Intercept__thetat_Intercept"
  )
  variables <- card_given(result)$card$variables
  expect_identical(variables$text[1:3], c(
    "kappa, subject 1", "kappa, subject 12",
    "kappa \u2013 thetat, correlation"
  ))
})

test_that("the checks are grouped by what they mean for the verdict", {
  skip_card_contents()
  given <- card_given(judged_run(
    missed = c(computation = "50%"),
    gating = c(recovery = FALSE, prior_predictive = TRUE)
  ))
  checks <- given$card$checks
  # every stage has a name; one that is new without one would show nothing
  expect_setequal(checks$stage, validation_stage_names())
  expect_false(anyNA(checks$name))
  row <- function(stage) as.list(checks[checks$stage == stage, ])
  counts <- "Count for the verdict"
  reported <- "Reported, do not change the verdict"
  expected <- list(
    sbc = list(group = counts, word = "Passed", gating = NA_character_),
    computation = list(group = counts, word = "Not passed", open = TRUE),
    # the plan's own choice, in each direction, and the default
    prior_predictive = list(group = counts, gating = NA_character_),
    recovery = list(group = reported, gating = "plan", word = "Passed"),
    identifiability = list(group = reported, gating = "default"),
    model_recovery = list(group = "Not run or not applicable", word = "Not run")
  )
  for (stage in names(expected)) {
    fields <- names(expected[[stage]])
    expect_identical(row(stage)[fields], expected[[stage]], info = stage)
  }
  # of several checks without a result, only the failed one is opened
  checks <- card_given(judged_run(
    absent = c(recovery = "failed", computation = "skipped")
  ))$card$checks
  expect_identical(checks$stage[checks$open], "recovery")
  expect_identical(
    unique(checks$group[checks$behind]),
    "Needed for a verdict, without a result"
  )
})

test_that("a verdict stored without a short form keeps its sentence", {
  skip_card_contents()
  result <- judged_run()
  short <- card_given(result)$card$criteria
  expect_true(any(short$short))
  result$verdicts[c("label", "needed", "shown")] <- NULL
  result$verdicts$value[[1L]] <- 0.123456
  long <- card_given(result)$card$criteria
  expect_false(any(long$short))
  expect_identical(long$label, result$verdicts$criterion)
  expect_true(all(is.na(long$needed)))
  expect_identical(long$shown[[1L]], "0.123")
  expect_identical(long$word, short$word)
})

test_that("the card names the version and the settings of its model", {
  skip_card_contents()
  # the small plan's data have the columns id and y
  base <- contents_run()
  made_by <- function(call, version = NA_character_) {
    result <- base
    attr(result$plan$model, "call") <- call
    result$run_info$model_version <- version
    result
  }
  without_data <- made_by(quote(sdm("y", activation = "laplace")), "simple")
  attr(without_data$prior_predictive, "data") <- NULL
  older <- made_by(quote(model("y")))
  older$run_info$model_version <- NULL
  older$plan$model$version <- "custom"
  cases <- list(
    "a setting beside the version" = list(
      made_by(quote(bmm::sdm(resp_error = "y", activation = "laplace")), "simple"),
      "version simple, activation laplace"
    ),
    "a version the call names as well" = list(
      made_by(quote(ezdm(mean_rt = "y", version = "3par")), "3par"),
      "version 3par"
    ),
    # neither is one value that can be printed
    "an object and a vector" = list(
      made_by(quote(sdt_mafc(response = "y", m = m_used, nt = c("a", "b")))), NULL
    ),
    "a number and a switch" = list(
      made_by(quote(model("y", nodes = 21, exact = TRUE))), "nodes 21, exact TRUE"
    ),
    "no version, stored as text" = list(made_by(quote(model("y")), "NA"), NULL),
    "a run that recorded no version" = list(older, "version custom"),
    "no call" = list(made_by(NULL, "simple"), "version simple"),
    # a column cannot be told from a setting
    "no data" = list(without_data, "version simple")
  )
  for (case in names(cases)) {
    expect_identical(
      card_given(cases[[case]][[1L]])$card$settings, cases[[case]][[2L]],
      info = case
    )
  }
})

test_that("the card knows a judgement that is not the run's own", {
  skip_card_contents()
  run <- contents_run()
  version <- run$run_info$bmmtools_version[[1L]]
  judged <- function(by, first = "another headline") {
    result <- run
    result["judged_by"] <- list(by)
    result$run_headline <- if (!is.null(first)) {
      utils::modifyList(result$headline, list(text = first))
    }
    result
  }
  cases <- list(
    "never judged again" = list(judged(NULL), NULL),
    "another version" = list(judged("99.0.0"), "version"),
    "another version, same headline" = list(
      judged("99.0.0", run$headline$text), "version"
    ),
    "same version, another headline" = list(judged(version), "build"),
    "same version, same headline" = list(
      judged(version, run$headline$text), NULL
    ),
    "same version, the run's headline not kept" = list(
      judged(version, NULL), NULL
    )
  )
  for (case in names(cases)) {
    expect_identical(
      card_given(cases[[case]][[1L]])$card$rejudged, cases[[case]][[2L]],
      info = case
    )
  }
})

# the calibration's curves

test_that("the calibration's curves are those its verdict was read from", {
  skip_card_contents()
  given <- card_given(contents_run())
  curves <- given$card$calibration$curves
  expect_null(given$card$calibration$reason)
  # the stored verdict: 1 for a variable whose curve leaves the band
  numbers <- given$numbers[given$numbers$metric == "outside_band", ]
  expect_setequal(unique(curves$variable), numbers$term)
  # a curve is the share of ranks at or below each point, from the ranks
  stats <- given$sbc$stats
  for (i in seq_len(nrow(numbers))) {
    curve <- curves[curves$variable == numbers$term[[i]], ]
    expect_identical(
      any(curve$ecdf < curve$lower - 1e-9 | curve$ecdf > curve$upper + 1e-9),
      numbers$value[[i]] == 1,
      info = numbers$term[[i]]
    )
    ranks <- stats[stats$variable == numbers$term[[i]], ]
    share <- vapply(curve$z, function(z) {
      mean(ranks$rank / (ranks$max_rank + 1) < z - 1e-9)
    }, numeric(1))
    expect_equal(curve$ecdf, share, info = numbers$term[[i]])
  }
})

test_that("without SBC, or with another band, the card has no curves", {
  skip_card_contents()
  result <- contents_run()
  local({
    local_mocked_bindings(
      is_installed = function(pkg, ...) !identical(pkg, "SBC"),
      .package = "rlang"
    )
    expect_identical(
      card_given(result)$card$calibration, list(reason = "SBC is not installed")
    )
  })
  # a stored verdict that the installed SBC does not give again
  at <- which(result$numbers$metric == "outside_band")[[1L]]
  result$numbers$value[[at]] <- 1 - result$numbers$value[[at]]
  calibration <- card_given(result)$card$calibration
  expect_null(calibration$curves)
  expect_match(calibration$reason, "gives another expected range", fixed = TRUE)
  # nor does a calibration without a result have any
  failed <- judged_run(absent = c(sbc = "failed"))
  expect_null(card_given(failed)$card$calibration)
})

test_that("an interval's limit is not printed on its true value", {
  skip_card_contents()
  result <- contents_run()
  rows <- which(result$recovery$level == "population")[1:3]
  result$recovery$estimate[rows] <- c(1.28, 0.0001, NA)
  result$recovery$ci_low[rows] <- c(1.05, 0.00005, 0)
  # 1.4976 and 1.5 agree to three digits, and the interval misses 1.5
  result$recovery$ci_high[rows] <- c(1.4976, NA, 1)
  result$recovery$true_value[rows] <- 1.5
  fits <- card_given(result)$card$fits
  expect_identical(
    fits$text[1:2], c("1.28 (1.05 to 1.498)", "0.0001 (5e-05 to \u2013)")
  )
  # a data set without an estimate has no interval to draw
  expect_identical(
    nrow(fits),
    sum(result$recovery$level %in% c("population", "sd")) - 1L
  )
})
