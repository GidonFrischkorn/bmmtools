# The per-subject prior-predictive default for models fitted to one row per
# trial (#62). Every expected value below is worked out by hand from the
# definitions (a (draw, subject) pair at the ceiling or floor), not read off
# the code. Models are built by hand: bmm 1.4.2 has no trial-row model, and
# a test against bmm's own constructors runs only where bmm has them.

trial_model <- function(cls, ..., trial_level = TRUE, response = "y") {
  stub_bmmodel(
    "d",
    links = list(d = "identity"),
    resp_vars = list(response = response),
    other_vars = c(list(...), list(trial_level = trial_level)),
    class = cls
  )
}

id_formula <- fake_bmmformula(d = d ~ 1 + (1 | id))

# draws x trials from a list of draws, each the concatenated trials
draws_matrix <- function(...) do.call(rbind, list(...))

# a one-hot array, one draw, from the category of each trial
one_hot <- function(category, k, names = NULL) {
  out <- array(0L, c(1L, length(category), k))
  for (t in seq_along(category)) out[1L, t, category[[t]]] <- 1L
  if (!is.null(names)) dimnames(out) <- list(NULL, NULL, names)
  out
}

abind_draws <- function(a, b) {
  out <- array(0L, c(2L, dim(a)[[2L]], dim(a)[[3L]]))
  out[1L, , ] <- a[1L, , ]
  out[2L, , ] <- b[1L, , ]
  out
}

per_subject <- function(model, yrep, data, formula = id_formula) {
  default_prior_summary(NULL, model, formula)(yrep, data)
}

stat <- function(rows, name) rows$value[rows$statistic == name]

yn_data <- function(n_subjects = 2L) {
  data.frame(
    id = factor(rep(seq_len(n_subjects), each = 4L)),
    s = rep(c(1L, 1L, 0L, 0L), n_subjects)
  )
}

test_that("is_trial_row() reads bmm's marker, and only it", {
  expect_true(is_trial_row(trial_model("sdt_yn")))
  expect_false(is_trial_row(trial_model("sdt_yn", trial_level = FALSE)))
  aggregated <- trial_model("sdt_yn", n_trials = "n")
  aggregated$other_vars$trial_level <- NULL
  expect_false(is_trial_row(aggregated))
})

test_that("sdt_yn: the ceiling is a conjunction, all 'old' is a floor (1)", {
  model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s")
  yrep <- draws_matrix(
    c(1, 1, 0, 0, 1, 1, 1, 1),
    c(0, 0, 0, 0, 1, 0, 1, 0)
  )
  rows <- per_subject(model, yrep, yn_data())
  expect_identical(unique(rows$response), "per subject")
  expect_identical(
    rows$statistic,
    c(
      "floor_rate", "ceiling_rate", "bound_rate_any",
      "index_q05", "index_q50", "index_q95"
    )
  )
  # pairs: (s1,d1) ceiling; (s2,d1) floor (all old); (s1,d2) floor (all
  # new); (s2,d2) neither
  expect_identical(stat(rows, "floor_rate"), 0.5)
  expect_identical(stat(rows, "ceiling_rate"), 0.25)
  expect_identical(stat(rows, "bound_rate_any"), 0.75)
  # index hit - fa over the pairs: 1, 0, 0, 0; type-7 q95 = 0 + 0.85 * 1
  expect_identical(stat(rows, "index_q50"), 0)
  expect_equal(stat(rows, "index_q95"), 0.85)
})

test_that("sdt_yn: a false alarm on a perfect hit rate is no ceiling (2)", {
  model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s")
  yrep <- draws_matrix(
    c(1, 1, 1, 0, 1, 1, 1, 1),
    c(0, 0, 0, 0, 1, 0, 1, 0)
  )
  rows <- per_subject(model, yrep, yn_data())
  expect_identical(stat(rows, "ceiling_rate"), 0)
})

test_that("sdt_yn: all 'old' and all 'new' are both floor (3)", {
  model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s")
  rows <- per_subject(model, draws_matrix(c(1, 1, 1, 1, 0, 0, 0, 0)), yn_data())
  expect_identical(stat(rows, "floor_rate"), 1)
  expect_identical(stat(rows, "ceiling_rate"), 0)
  # a hit rate of 1 with a false-alarm rate of 0.5 is neither
  rows <- per_subject(model, draws_matrix(c(1, 1, 1, 0, 0, 0, 0, 0)), yn_data())
  expect_identical(stat(rows, "floor_rate"), 0.5)
})

test_that("sdt_mafc: all correct, all wrong, mixed (4)", {
  model <- trial_model(c("sdt", "sdt_mafc"), m = 4)
  data <- data.frame(id = factor(rep(1:3, each = 2L)))
  rows <- per_subject(model, draws_matrix(c(1, 1, 0, 0, 1, 0)), data)
  expect_identical(stat(rows, "ceiling_rate"), 1 / 3)
  expect_identical(stat(rows, "floor_rate"), 1 / 3)
  expect_identical(stat(rows, "index_q50"), 0.5)
})

test_that("sdt_rating: AUC with ties counted one half (5)", {
  model <- trial_model(c("sdt", "sdt_rating", "sdt_rating_standard"),
    stimulus = "s"
  )
  data <- yn_data(3L)
  yrep <- draws_matrix(c(4, 3, 2, 1, 3, 3, 3, 3, 3, 2, 2, 1))
  rows <- per_subject(model, yrep, data)
  # AUC: 1 (ceiling); 0.5, one rating throughout (floor); (1 + 1 + 0.5 +
  # 1) / 4 = 0.875 (neither)
  expect_identical(stat(rows, "ceiling_rate"), 1 / 3)
  expect_identical(stat(rows, "floor_rate"), 1 / 3)
  expect_identical(stat(rows, "index_q50"), 0.875)
})

test_that("sdt_ranking: one row per rate, last rank from the draws (6)", {
  # `m` names a column: the last rank must come from the array, not here
  model <- trial_model(c("sdt", "sdt_ranking"),
    m = "set_size",
    response = "k"
  )
  data <- data.frame(id = factor(rep(1:3, each = 2L)), set_size = 3L)
  yrep <- one_hot(c(1, 1, 3, 3, 1, 2), 3L)
  rows <- per_subject(model, yrep, data)
  expect_identical(unique(rows$response), "per subject")
  expect_identical(sum(rows$statistic == "floor_rate"), 1L)
  expect_identical(stat(rows, "ceiling_rate"), 1 / 3)
  expect_identical(stat(rows, "floor_rate"), 1 / 3)
  # share ranked first: 1, 0, 0.5
  expect_identical(stat(rows, "index_q50"), 0.5)
})

test_that("rates count subjects, not pooled trials (7)", {
  model <- trial_model(c("sdt", "sdt_mafc"), m = 2)
  data <- data.frame(id = factor(rep(1:2, each = 3L)))
  rows <- per_subject(model, draws_matrix(c(1, 1, 1, 0, 0, 0)), data)
  # pooled, the six trials are neither all correct nor all wrong
  expect_identical(stat(rows, "ceiling_rate"), 0.5)
  expect_identical(stat(rows, "floor_rate"), 0.5)
})

test_that("mpt: a floor, no ceiling and no index (8)", {
  model <- stub_bmmodel(
    "d",
    links = list(d = "logit"),
    resp_vars = list(resp_cats = c("old", "new")),
    other_vars = list(
      tree_id = "item_type", response = "resp",
      trial_level = TRUE
    ),
    class = "mpt"
  )
  data <- data.frame(id = factor(rep(1:2, each = 3L)))
  yrep <- one_hot(c(1, 1, 1, 1, 2, 1), 2L, c("old", "new"))
  rows <- per_subject(model, yrep, data)
  expect_identical(
    rows$statistic, c("floor_rate", "ceiling_rate", "bound_rate_any")
  )
  expect_identical(stat(rows, "floor_rate"), 0.5)
  expect_identical(stat(rows, "ceiling_rate"), NA_real_)
  expect_identical(stat(rows, "bound_rate_any"), NA_real_)
})

test_that("sdt_cdp: old judgments are every category but new<k>", {
  model <- stub_bmmodel(
    "d",
    links = list(d = "identity"),
    resp_vars = list(judgment = "judgment", confidence = "confidence"),
    other_vars = list(
      stimulus = "s", n_new = 2, n_old = 1,
      trial_level = TRUE
    ),
    class = c("sdt", "sdt_cdp")
  )
  cats <- c("new1", "new2", "know3", "remember3")
  data <- yn_data(3L)
  # s1: old items remember3/know3, new items new1/new2 (ceiling);
  # s2: new1 throughout (floor); s3: one old item judged new (neither)
  yrep <- one_hot(c(4, 3, 1, 2, 1, 1, 1, 1, 4, 1, 2, 2), 4L, cats)
  rows <- per_subject(model, yrep, data)
  expect_identical(stat(rows, "ceiling_rate"), 1 / 3)
  expect_identical(stat(rows, "floor_rate"), 1 / 3)
  # index hit - fa: 1, 0, 0.5
  expect_identical(stat(rows, "index_q50"), 0.5)
})

test_that("a trial-row model with no entry gets NA rates (9)", {
  model <- trial_model("psychometric_function", intensity = "x")
  data <- data.frame(id = factor(rep(1:2, each = 2L)))
  yrep <- draws_matrix(c(0, 1, 1, 1), c(1, 1, 0, 0))
  expect_message(
    rows <- per_subject(model, yrep, data),
    class = "bmmtools_message_trial_row_unknown"
  )
  expect_identical(unique(rows$response), "y")
  expect_identical(stat(rows, "floor_rate"), NA_real_)
  expect_identical(stat(rows, "ceiling_rate"), NA_real_)
  expect_identical(stat(rows, "q95"), 1)
})

test_that("prior_check(): per subject, said once per call, no n_trials (10)", {
  model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s")
  # subject 2 has no noise trial
  data <- data.frame(
    id = factor(rep(1:2, each = 4L)),
    s = c(1L, 1L, 0L, 0L, 1L, 1L, 1L, 1L),
    y = 0L
  )
  mock <- prior_mock_fitter(draws_matrix(c(1, 1, 0, 0, 0, 1, 1, 0)))
  messages <- list()
  out <- withCallingHandlers(
    prior_check(
      model, id_formula, data,
      prior = list(a = fake_prior(), b = fake_prior("normal(0, 2)")),
      .fitter = mock$fitter
    ),
    message = function(m) {
      messages[[length(messages) + 1L]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  missing <- vapply(
    messages, inherits, logical(1), "bmmtools_message_missing_cells"
  )
  expect_identical(sum(missing), 1L)
  texts <- vapply(messages, conditionMessage, character(1))
  expect_false(any(grepl("n_trials", texts, fixed = TRUE)))
  expect_identical(attr(out, "rate_unit"), "subject")
  expect_match(attr(out, "range_reason"), "per simulated subject")
  # subject 1 alone, at the ceiling, under both sets
  expect_identical(out$value[out$statistic == "ceiling_rate"], c(1, 1))
  expect_identical(unique(out$response), "per subject")
})

test_that("an aggregated sdt_yn keeps its per-cell rows (11)", {
  data <- data.frame(id = factor(1:2), n = c(4L, 4L), y = 0L)
  yrep <- matrix(c(0, 2, 4, 4), nrow = 2L)
  # counts 0, 2, 4, 4 out of 4: floor 1/4, ceiling 2/4; type-7 quantiles
  # 3, 4, 4
  reference <- tibble::tibble(
    response = "y",
    statistic = c("floor_rate", "ceiling_rate", "q50", "q90", "q95"),
    value = c(0.25, 0.5, 3, 4, 4)
  )
  for (level in list(NULL, FALSE)) {
    model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s", n_trials = "n")
    model$other_vars$trial_level <- level
    range <- response_range(model, data)
    expect_identical(default_prior_summary(range, model)(yrep, data), reference)
    out <- suppressMessages(prior_check(
      model, id_formula, data,
      .fitter = prior_mock_fitter(yrep)$fitter
    ))
    expect_identical(attr(out, "rate_unit"), "cell")
    expect_null(attr(out, "range_reason"))
  }
})

test_that("a range given on trial rows keeps the per-cell meaning (12)", {
  model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s")
  data <- yn_data()
  data$y <- 0L
  yrep <- draws_matrix(c(1, 1, 0, 0, 1, 1, 1, 1), c(0, 0, 0, 0, 1, 0, 1, 0))
  out <- suppressMessages(prior_check(
    model, id_formula, data,
    range = c(0, 1), .fitter = prior_mock_fitter(yrep)$fitter
  ))
  expect_identical(attr(out, "rate_unit"), "cell")
  expect_identical(unique(out$response), "y")
  # 8 zeros among 16 cells
  expect_identical(out$value[out$statistic == "floor_rate"], 0.5)
})

test_that("a user summary has no rate unit, and no n_trials message", {
  model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s")
  data <- yn_data()
  data$y <- 0L
  # the inner expectation sees every message before the outer muffle
  suppressMessages(expect_no_message(
    out <- prior_check(
      model, id_formula, data,
      summary = function(yrep, data) {
        tibble::tibble(statistic = "m", value = mean(yrep))
      },
      .fitter = prior_mock_fitter(matrix(1, 2L, 8L))$fitter
    ),
    message = "n_trials"
  ))
  expect_identical(attr(out, "rate_unit"), NA_character_)
})

test_that("no single grouping factor gives NA rates and says so (13)", {
  model <- trial_model(c("sdt", "sdt_mafc"), m = 2)
  data <- data.frame(id = factor(rep(1:2, each = 2L)), session = 1L)
  yrep <- draws_matrix(c(1, 1, 0, 0))
  formulas <- list(
    none = fake_bmmformula(d = d ~ 1),
    two = fake_bmmformula(d = d ~ 1 + (1 | id), c = c ~ 1 + (1 | session)),
    absent = fake_bmmformula(d = d ~ 1 + (1 | subject))
  )
  for (formula in formulas) {
    expect_message(
      rows <- per_subject(model, yrep, data, formula),
      class = "bmmtools_message_no_subject"
    )
    expect_identical(unique(rows$response), "per subject")
    expect_true(all(is.na(rows$value)))
  }
})

test_that("formula_groups() reads bars, double bars, IDs and gr()", {
  f <- fake_bmmformula(
    a = a ~ 1 + (1 | p | id),
    b = b ~ x + (x || id),
    c = c ~ 1 + (1 | gr(id, by = cond))
  )
  expect_identical(formula_groups(f), "id")
  expect_identical(formula_groups(y ~ 1), character())
})

test_that("a subject without noise trials is left out, said once (14)", {
  model <- trial_model(c("sdt", "sdt_yn"), stimulus = "s")
  data <- data.frame(
    id = factor(rep(1:3, each = 4L)),
    s = c(1L, 1L, 0L, 0L, 1L, 1L, 1L, 1L, 1L, 1L, 0L, 0L)
  )
  # s1 ceiling, s2 lacks noise trials, s3 floor
  yrep <- draws_matrix(c(1, 1, 0, 0, 1, 1, 1, 1, 0, 0, 0, 0))
  summarise <- default_prior_summary(NULL, model, id_formula)
  expect_message(
    rows <- summarise(yrep, data),
    class = "bmmtools_message_missing_cells"
  )
  expect_identical(stat(rows, "ceiling_rate"), 0.5)
  expect_identical(stat(rows, "floor_rate"), 0.5)
  # the second prior set in the same call is not told again
  expect_no_message(summarise(yrep, data))
})

test_that("missing trials are left out of a subject's rates", {
  model <- trial_model(c("sdt", "sdt_mafc"), m = 2)
  data <- data.frame(id = factor(rep(1:2, each = 3L)))
  # s1: 1, 1, NA is all correct; s2: NA throughout is NA, not a pair
  rows <- per_subject(model, draws_matrix(c(1, 1, NA, NA, NA, NA)), data)
  expect_identical(stat(rows, "ceiling_rate"), 1)
  expect_identical(stat(rows, "floor_rate"), 0)
})

test_that("one draw and one subject give rates of 0 or 1", {
  model <- trial_model(c("sdt", "sdt_mafc"), m = 2)
  data <- data.frame(id = factor(c(1, 1)))
  rows <- per_subject(model, draws_matrix(c(1, 1)), data)
  expect_identical(stat(rows, "ceiling_rate"), 1)
  expect_identical(stat(rows, "floor_rate"), 0)
})

test_that("a new bmmtools version changes every stage key (22)", {
  skip_if_not_installed("bmm")
  plan <- small_validation_plan()
  key <- function(version, stage) {
    local_mocked_bindings(package_version_string = function(pkg) {
      if (identical(pkg, "bmmtools")) version else "1.0.0"
    })
    stage_input_hash(plan, stage, list())
  }
  for (stage in validation_stage_table()$stage) {
    expect_false(identical(key("0.3.1.9000", stage), key("0.3.2", stage)))
  }
})

test_that("the verdict says per simulated subject (23)", {
  rows <- tibble::tibble(
    prior = "default", response = "per subject",
    statistic = c("floor_rate", "ceiling_rate", "bound_rate_any"),
    value = c(0.05, 0.02, 0.07)
  )
  criteria <- list(prior_bound_rate_max = 0.1)
  subject <- verdict_prior_predictive(
    list(
      prior_predictive = new_bmmtools_prior_check(rows, rate_unit = "subject")
    ),
    criteria
  )
  expect_match(subject$criterion, "per simulated subject", fixed = TRUE)
  # the largest of floor and ceiling; bound_rate_any is not judged
  expect_identical(subject$value, 0.05)
  cell <- verdict_prior_predictive(
    list(
      prior_predictive = new_bmmtools_prior_check(rows, rate_unit = "cell")
    ),
    criteria
  )
  expect_no_match(cell$criterion, "per simulated subject", fixed = TRUE)
})

test_that("bmm's own trial-row constructors reach the entries", {
  skip_if_not_installed("bmm")
  built <- tryCatch(bmm::sdt_yn("y", "s"), error = function(e) NULL)
  skip_if_not(
    is_trial_row(built),
    "this bmm builds no trial-row model (before 1.5.0)"
  )
  models <- list(
    built,
    bmm::sdt_mafc("y", m = 4),
    bmm::sdt_rating("rating", "s", n_ratings = 6),
    bmm::sdt_ranking("k", m = 4)
  )
  for (model in models) {
    expect_true(is_trial_row(model))
    expect_false(is.null(trial_row_entry(model)))
  }
  expect_false(is_trial_row(bmm::sdt_yn("y", "s", n_trials = "n")))
  # the stimulus field the entries read is the one bmm records
  rows <- per_subject(
    built,
    draws_matrix(c(1, 1, 0, 0, 1, 1, 1, 1), c(0, 0, 0, 0, 1, 0, 1, 0)),
    yn_data()
  )
  expect_identical(stat(rows, "floor_rate"), 0.5)
  expect_identical(stat(rows, "ceiling_rate"), 0.25)
})

test_that("sdt_cdp: categories are read by position, not by name (fix 1)", {
  model <- trial_model(c("sdt", "sdt_cdp"),
    stimulus = "s", n_new = 2, n_old = 1
  )
  data <- yn_data(3L)
  category <- c(4, 3, 1, 2, 1, 1, 1, 1, 4, 1, 2, 2)
  canonical <- one_hot(category, 4L, c("new1", "new2", "know3", "remember3"))
  reference <- per_subject(model, canonical, data)
  # bmm develop renames the categories cdp1..cdpK; none at all is possible
  renamed <- one_hot(category, 4L, paste0("cdp", 1:4))
  expect_identical(per_subject(model, renamed, data), reference)
  expect_identical(per_subject(model, one_hot(category, 4L), data), reference)
  expect_identical(stat(reference, "ceiling_rate"), 1 / 3)
  expect_identical(stat(reference, "index_q50"), 0.5)
})

test_that("sdt_ranking: a set-size column sets each trial's last rank (fix 2)", {
  model <- trial_model(c("sdt", "sdt_ranking"), m = "set_size", response = "k")
  data <- data.frame(id = factor(c(1, 1)), set_size = c(3L, 4L))
  # four categories; the target is ranked last on both trials (3rd of 3,
  # 4th of 4), so the subject sits at the floor
  yrep <- one_hot(c(3, 4), 4L)
  rows <- per_subject(model, yrep, data)
  expect_identical(stat(rows, "floor_rate"), 1)
  expect_identical(stat(rows, "ceiling_rate"), 0)
  # a constant m keeps the array's category count
  fixed <- trial_model(c("sdt", "sdt_ranking"), m = 4, response = "k")
  expect_identical(
    stat(per_subject(fixed, one_hot(c(4, 4), 4L), data), "floor_rate"), 1
  )
})

test_that("array models over several draws (fix: one_hot_category)", {
  model <- trial_model(c("sdt", "sdt_ranking"), m = 3, response = "k")
  data <- data.frame(id = factor(rep(1:2, each = 2L)))
  one <- function(category) one_hot(category, 3L)
  yrep <- abind_draws(one(c(1, 1, 3, 3)), one(c(3, 3, 1, 2)))
  rows <- per_subject(model, yrep, data)
  # draw 1: subject 1 ceiling, subject 2 floor; draw 2: floor, neither
  expect_identical(stat(rows, "ceiling_rate"), 1 / 4)
  expect_identical(stat(rows, "floor_rate"), 2 / 4)
  cdp <- trial_model(c("sdt", "sdt_cdp"), stimulus = "s", n_new = 1)
  cyrep <- abind_draws(
    one_hot(c(3, 2, 1, 1), 3L), one_hot(c(3, 2, 2, 1), 3L)
  )
  rows <- per_subject(cdp, cyrep, yn_data(1L))
  # draw 1: hit 1, fa 0 (ceiling); draw 2: hit 1, fa 0.5
  expect_identical(stat(rows, "ceiling_rate"), 1 / 2)
  expect_identical(stat(rows, "index_q50"), 0.75)
})

test_that("the verdict text names the unit once, with single spaces (fix 3)", {
  cell <- structure(
    tibble::tibble(
      prior = "default", response = "y",
      statistic = "floor_rate", value = 0.1
    ),
    rate_unit = "cell"
  )
  subject <- cell
  attr(subject, "rate_unit") <- "subject"
  bare <- tibble::tibble(
    prior = "default", response = "y", statistic = "floor_rate",
    value = 0.1
  )
  criteria <- list(prior_bound_rate_max = 0.25)
  bar <- fmt(0.25)
  expected_cell <- sprintf(
    "largest floor or ceiling rate of the prior predictive draws under %s at most %s",
    "bmm's default priors", bar
  )
  text <- function(x) {
    verdict_prior_predictive(list(prior_predictive = x), criteria)
  }
  pull <- function(v) {
    v <- as.data.frame(v)
    v[[intersect(c("criterion", "check", "text"), names(v))[[1L]]]][[1L]]
  }
  expect_identical(pull(text(cell)), expected_cell)
  expect_identical(pull(text(bare)), expected_cell)
  expect_identical(
    pull(text(subject)),
    sprintf(
      "largest floor or ceiling rate per simulated subject (draw × subject) of the prior predictive draws under %s at most %s",
      "bmm's default priors", bar
    )
  )
})
