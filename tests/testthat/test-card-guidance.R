# card_guidance(): what each design of a validation supports, and the
# median subject-level r it labels. Expected values are hand computations,
# base R's cor() and median(), or the numbers the guidance selects from.

subject_rows <- function(estimates, truths) {
  replication <- rep(seq_along(estimates), lengths(estimates))
  id <- as.character(sequence(lengths(estimates)))
  list(
    estimates = fake_estimates("kappa",
      estimate = unlist(estimates), level = "subject", id = id,
      replication = replication
    ),
    truth = fake_truth("kappa", unlist(truths),
      id = id, replication = replication
    )
  )
}

test_that("r_median is the median of the per-replication r", {
  m <- list(
    c(0.1, 0.5, 0.9, 1.6), c(-0.2, 0.4, 0.3, 1.1), c(0.3, 0.2, 0.8, 0.6)
  )
  t <- list(c(0, 0.7, 0.8, 1.9), c(-0.5, 0.2, 0.6, 1.0), c(0.1, 0.4, 0.5, 1.2))
  rows <- subject_rows(m, t)
  out <- summary(recover_subjects(
    rows$estimates, rows$truth,
    scale = "link"
  ))
  by_hand <- stats::median(vapply(seq_along(m), function(i) {
    stats::cor(m[[i]], t[[i]])
  }, double(1)))
  expect_equal(out$r_median, by_hand, tolerance = 1e-12)
})

test_that("r_median needs two replications with an r", {
  t <- c(0, 0.7, 0.8, 1.9)
  cases <- list(
    one_replication = list(m = list(c(0.1, 0.5, 0.9, 1.6)), t = list(t)),
    # a replication whose estimates do not vary has no r
    one_with_r = list(
      m = list(c(0.1, 0.5, 0.9, 1.6), rep(0.4, 4)), t = list(t, t)
    )
  )
  for (case in names(cases)) {
    rows <- subject_rows(cases[[case]]$m, cases[[case]]$t)
    out <- summary(recover_subjects(
      rows$estimates, rows$truth,
      scale = "link"
    ))
    expect_identical(out$r_median, NA_real_, info = case)
  }
  population <- summary(recover(
    fake_estimates("kappa", c(1, 2, 3), replication = 1:3),
    fake_truth("kappa", c(1.1, 2.2, 2.9), replication = 1:3),
    scale = "link"
  ))
  expect_identical(population$r_median, NA_real_)
})

# A result of the stub plan with one median r per design and parameter, in
# the order given: three designs by three subject-varying parameters
median_r_result <- function(values) {
  plan <- validation_plan(
    gating_model(),
    grid = data.frame(n_subjects = 20L, n_trials = c(30L, 100L, 300L)),
    sds = c(drift = 0.5, bound = 0.2, ndt = 0.1),
    seed = 1
  )
  slots <- expand.grid(
    term = c("drift", "bound", "ndt"),
    condition = c("20 x 30", "20 x 100", "20 x 300"),
    stringsAsFactors = FALSE
  )[seq_along(values), ]
  numbers <- dplyr::bind_rows(empty_card_numbers(), tibble::tibble(
    stage = "recovery", condition = slots$condition, level = "subject",
    term = slots$term, metric = "r_median", value = as.double(values),
    mcse = NA_real_
  ))
  structure(list(plan = plan, numbers = numbers), class = "bmmtools_validation")
}

test_that("a median r is labelled at 0.90, 0.80 and 0.70 and printed so", {
  # digits: the fewest from three at which the rounded value keeps its label.
  # 0.8999999 rounds to 0.9 up to six digits; the double nearest 0.79985 lies
  # just below it, so four digits give 0.7998
  cases <- tibble::tribble(
    ~r,        ~label,            ~digits,
    0.95,      "good",            3L,
    0.9,       "good",            3L,
    0.8999999, "adequate",        7L,
    0.8996,    "adequate",        4L,
    0.8,       "adequate",        3L,
    0.79985,   "limited",         4L,
    0.7,       "limited",         3L,
    0.6999999, "not recommended", 7L,
    NA,        NA,                NA
  )
  out <- card_guidance(median_r_result(cases$r))
  expect_identical(out$value, cases$r)
  expect_identical(out$label, cases$label)
  expect_identical(attr(out, "digits"), cases$digits)
})

# A result of the stub plan whose numbers hold the rows the guidance
# selects and rows of the same metrics it must leave out: an SD row, a
# pooled condition, a parameter that does not vary between subjects
guidance_result <- function() {
  plan <- validation_plan(
    gating_model(),
    grid = data.frame(n_subjects = c(20L, 50L), n_trials = c(30L, 100L)),
    sds = c(drift = 0.5, bound = 0.2, ndt = 0),
    seed = 1
  )
  row <- function(stage, condition, level, term, metric, value) {
    tibble::tibble(
      stage = stage, condition = condition, level = level, term = term,
      metric = metric, value = as.double(value), mcse = NA_real_
    )
  }
  numbers <- dplyr::bind_rows(
    empty_card_numbers(),
    row("recovery", "20 x 30", "population", "drift", "ci_width", 0.4),
    row("recovery", "20 x 30", "sd", "drift", "ci_width", 9),
    row("recovery", "50 x 100", "population", "drift", "ci_width", 0.2),
    row("recovery", "20 x 30", "subject", "drift", "r_median", 0.79985),
    row("recovery", "20 x 30", "subject", "ndt", "r_median", 0.1),
    row("recovery", "50 x 100", "subject", "drift", "r_median", 0.93),
    row("recovery", "50 x 100", "subject", "bound", "r_median", NA),
    row("recovery", "all", "subject", "drift", "coverage", 0.95),
    row(
      "individual_differences", "20 x 30", "model", "bound__drift", "power",
      0.3
    ),
    row(
      "individual_differences", "20 x 30", "model", "bound__ndt",
      "false_positive_rate", 0.1
    ),
    row(
      "individual_differences", "20 x 30", "draws", "bound__drift", "power",
      0.6
    ),
    row("computation", "20 x 30", NA, NA, "n_low_ess_only", 2),
    row("computation", "all", NA, NA, "n_low_ess_only", 2),
    row("computation", "from 100 trials", NA, NA, "n_cells", 10)
  )
  structure(
    list(plan = plan, numbers = numbers),
    class = "bmmtools_validation"
  )
}

test_that("the guidance selects its rows from the numbers, by design", {
  result <- guidance_result()
  out <- card_guidance(result)
  expect_named(out, c(
    "condition", "n_subjects", "n_trials", "purpose", "term", "metric",
    "value", "label"
  ))
  want <- tibble::tibble(
    condition = c(rep("20 x 30", 5L), rep("50 x 100", 3L)),
    purpose = c(
      "population means", "correlations", "correlations",
      "subject estimates", "sampling", "population means",
      "subject estimates", "subject estimates"
    ),
    term = c(
      "drift", "bound__drift", "bound__ndt", "drift", NA, "drift", "drift",
      "bound"
    ),
    metric = c(
      "ci_width", "power", "false_positive_rate", "r_median",
      "n_low_ess_only", "ci_width", "r_median", "r_median"
    ),
    value = c(0.4, 0.3, 0.1, 0.79985, 2, 0.2, 0.93, NA)
  )
  for (column in names(want)) {
    expect_identical(out[[column]], want[[column]], info = column)
  }
  expect_identical(out$n_subjects, c(rep(20L, 5L), rep(50L, 3L)))
  expect_identical(out$n_trials, c(rep(30L, 5L), rep(100L, 3L)))
  expect_identical(
    out$label,
    c(NA, NA, NA, "limited", NA, NA, "good", NA)
  )
  expect_identical(attr(out, "digits"), c(NA, NA, NA, 4L, NA, NA, 3L, NA))
})

test_that("an older stored result gives a partial guidance, with a message", {
  result <- guidance_result()
  numbers <- result$numbers
  result$numbers <- numbers[
    !numbers$metric %in% c("r_median", "power", "false_positive_rate"),
  ]
  messages <- character()
  out <- withCallingHandlers(
    card_guidance(result),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(messages, "stored before the guidance was recorded", all = FALSE)
  # the way to the full table without a fit
  expect_match(messages, "rejudge_validation()", fixed = TRUE, all = FALSE)
  # population means at both designs and the sampling row at 20 x 30
  expect_identical(
    out$purpose,
    c("population means", "sampling", "population means")
  )
  expect_identical(out$value, c(0.4, 2, 0.2))
})

test_that("complete numbers give no message, with or without items to guide", {
  cases <- list(
    complete = guidance_result(),
    none_to_guide = guidance_result()
  )
  numbers <- cases$none_to_guide$numbers
  cases$none_to_guide$numbers <- numbers[numbers$stage == "computation", ]
  cases$no_rows <- guidance_result()
  cases$no_rows$numbers <- empty_card_numbers()
  for (case in names(cases)) {
    expect_no_message(card_guidance(cases[[case]]))
  }
  expect_identical(nrow(card_guidance(cases$no_rows)), 0L)
})

test_that("a plan without varying parameters has no subject estimates", {
  result <- guidance_result()
  result$plan <- validation_plan(
    gating_model(),
    grid = result$plan$grid, sds = c(drift = 0, bound = 0, ndt = 0),
    seed = 1
  )
  out <- card_guidance(result)
  expect_false("subject estimates" %in% out$purpose)
  expect_true("population means" %in% out$purpose)
})

test_that("card_guidance refuses what is not a validation result", {
  expect_error(card_guidance(list()), "validation result")
})

test_that("a run stores the guidance of its own numbers", {
  skip_validation_run()
  skip_if_no_bmm_model("mixture2p")
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  expect_no_message(guidance <- card_guidance(result))
  expect_identical(result$guidance, guidance)
  expect_setequal(
    unique(guidance$purpose),
    c("population means", "correlations", "subject estimates", "sampling")
  )
  # every value is the one row of the numbers with its stage, level,
  # design, term and metric
  numbers <- result$numbers
  source <- tibble::tibble(
    purpose = c(
      "population means", "correlations", "subject estimates", "sampling"
    ),
    stage = c("recovery", "individual_differences", "recovery", "computation"),
    level = c("population", "model", "subject", NA)
  )
  for (i in seq_len(nrow(guidance))) {
    from <- source[source$purpose == guidance$purpose[[i]], ]
    term <- guidance$term[[i]]
    at <- numbers$stage == from$stage &
      numbers$condition %in% guidance$condition[[i]] &
      numbers$metric == guidance$metric[[i]] &
      (if (is.na(from$level)) {
        is.na(numbers$level)
      } else {
        numbers$level %in% from$level
      }) &
      (if (is.na(term)) is.na(numbers$term) else numbers$term %in% term)
    info <- paste(guidance$condition[[i]], term, guidance$metric[[i]])
    expect_identical(sum(at), 1L, info = info)
    expect_identical(numbers$value[at], guidance$value[[i]], info = info)
  }

  # every correlation has a power and a false-positive-rate row per design
  cors <- result$individual_differences
  expect_true(nrow(cors) > 0L)
  for (metric in c("power", "false_positive_rate")) {
    at <- numbers$stage == "individual_differences" & numbers$metric == metric
    rows <- numbers[at, ]
    expect_setequal(
      paste(rows$condition, rows$term),
      paste(cors$condition, cors$term)
    )
  }
  # the median r of each design and parameter is the summary's
  subject <- summary(result$recovery)
  subject <- subject[subject$level == "subject", ]
  median_r <- guidance[guidance$metric == "r_median", ]
  expect_identical(nrow(median_r), nrow(subject))
  at <- match(
    paste(median_r$n_subjects, median_r$n_trials, median_r$term),
    paste(subject$n_subjects, subject$n_trials, subject$term)
  )
  expect_identical(median_r$value, subject$r_median[at])
})

test_that("a stored card's guidance labels ezdm's bound at 50 x 30 limited", {
  path <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  path <- file.path(path, "ezdm.rds")
  skip_if_not(file.exists(path), "the stored cards are not in this checkout")
  result <- readRDS(path)
  # the stored numbers predate r_median; the numbers of the stored stages
  result$numbers <- card_numbers(result)
  expect_no_message(out <- card_guidance(result))

  grid <- result$plan$grid
  designs <- sprintf("%d x %d", grid$n_subjects, grid$n_trials)
  purposes <- c(
    "population means", "correlations", "subject estimates", "sampling"
  )
  for (design in designs) {
    expect_setequal(out$purpose[out$condition == design], purposes)
  }
  median_r <- out[out$metric == "r_median", ]
  expect_identical(nrow(median_r), 3L * length(designs))
  expect_false(anyNA(median_r$label))
  expect_true(all(is.na(out$label[out$metric != "r_median"])))
  # the median of the ten per-fit r, by an independent script: 0.79985
  at <- median_r$condition == "50 x 30" & median_r$term == "bound"
  bound <- median_r[at, ]
  expect_equal(bound$value, 0.79985, tolerance = 1e-4)
  expect_identical(bound$label, "limited")
})

test_that("card_numbers() reports the detection rates of the correlations", {
  plan <- validation_plan(gating_model(), seed = 1)
  # the individual-differences table as the stage leaves it: one zero and
  # one non-zero correlation at one design, ten replications
  table <- empty_cor_recovery_summary()[c(NA_integer_, NA_integer_), ]
  table <- dplyr::bind_cols(condition = c("20 x 30", "20 x 30"), table)
  table$term <- c("bound__ndt", "bound__drift")
  table$estimator <- "model"
  table$scale <- "link"
  table$n_replications <- 10L
  table$true_value <- c(0, 0.4)
  table$rejection_rate <- c(0.1, 0.3)
  table$false_positive_rate <- c(0.1, NA)
  table$power <- c(NA, 0.3)
  result <- structure(
    list(
      plan = plan,
      stages = tibble::tibble(
        stage = "individual_differences", seconds = NA_real_
      ),
      individual_differences = table
    ),
    class = "bmmtools_validation"
  )
  numbers <- card_numbers(result)
  # numbers not stored are computed in full: nothing is missing
  expect_no_message(card_guidance(result))
  pick <- function(term, metric) {
    at <- numbers$stage == "individual_differences" &
      numbers$term == term & numbers$metric == metric
    numbers[at, ]
  }
  # binomial at (x + 1) / (n + 2), as card_numbers() documents: 3 of 10
  # gives 4 / 12, 1 of 10 gives 2 / 12
  want <- list(
    list(
      term = "bound__drift", metric = "power", value = 0.3,
      mcse = sqrt(4 / 12 * 8 / 12 / 10)
    ),
    list(
      term = "bound__ndt", metric = "false_positive_rate", value = 0.1,
      mcse = sqrt(2 / 12 * 10 / 12 / 10)
    ),
    list(
      term = "bound__ndt", metric = "power", value = NA_real_,
      mcse = NA_real_
    ),
    list(
      term = "bound__drift", metric = "false_positive_rate",
      value = NA_real_, mcse = NA_real_
    )
  )
  for (case in want) {
    row <- pick(case$term, case$metric)
    info <- paste(case$term, case$metric)
    expect_identical(nrow(row), 1L, info = info)
    expect_identical(row$level, "model", info = info)
    expect_equal(row$value, case$value, info = info)
    expect_equal(row$mcse, case$mcse, tolerance = 1e-12, info = info)
  }
})
