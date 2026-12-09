# design_check() over the mock fitter: the mock returns 0 for every
# estimate, so these tests read what was simulated, what was passed to the
# grid and what was fitted, never a rate.

dc_model <- function() {
  bmm::mixture2p(resp_error = "y")
}

dc_two <- list(kappa = c(A = 8, B = 5), thetat = 0.75)

# the default arguments with those of `...` put in place; an argument given
# as NULL is passed as NULL
dc_args <- function(dir, mock, ...) {
  args <- list(
    model = dc_model(), pars = dc_two, n_subjects = 6, n_trials = 20,
    sds = c(kappa = 0.3, thetat = 0.5),
    effect_sds = c(kappa = 0.15, thetat = 0.2),
    dir = dir, reps = 1, seed = 11, .fitter = mock$fitter
  )
  given <- list(...)
  args[names(given)] <- given
  args
}

dc_run <- function(dir, mock = grid_mock_fitter(), ...) {
  suppressMessages(do.call(design_check, dc_args(dir, mock, ...)))
}

truth_of <- function(x, level, term) {
  unique(x$true_value[x$level == level & x$term == term])
}

test_that("without conditions the given values are the population truth", {
  skip_if_no_bmm_model("mixture2p")
  x <- dc_run(
    withr::local_tempdir(),
    pars = c(kappa = 8, thetat = 0.75), effect_sds = NULL
  )
  expect_equal(truth_of(x, "population", "kappa"), 8, tolerance = 1e-12)
  expect_equal(truth_of(x, "population", "thetat"), 0.75, tolerance = 1e-12)
  link_pars <- attr(x, "design_check")$link_pars
  expect_equal(
    link_pars$link_value[match(c("kappa", "thetat"), link_pars$parameter)],
    c(log(8), stats::qlogis(0.75)),
    tolerance = 1e-12
  )
  expect_setequal(unique(x$level), c("population", "sd", "subject"))
  expect_false(any(x$level == "effect"))
})

test_that("a list of single numbers is a design without conditions", {
  skip_if_no_bmm_model("mixture2p")
  x <- dc_run(
    withr::local_tempdir(),
    pars = list(kappa = 8, thetat = 0.75), effect_sds = NULL
  )
  expect_null(attr(x, "design_check")$conditions)
  expect_false(any(x$level == "effect"))
})

test_that("a condition effect is the treatment contrast on the link scale", {
  skip_if_no_bmm_model("mixture2p")
  x <- dc_run(withr::local_tempdir())
  expect_equal(
    truth_of(x, "effect", "kappa_condition1"), log(5) - log(8),
    tolerance = 1e-12
  )
  expect_identical(truth_of(x, "effect", "thetat_condition1"), 0)
  expect_identical(attr(x, "design_check")$conditions, c("A", "B"))

  reversed <- dc_run(
    withr::local_tempdir(),
    pars = list(kappa = c(B = 5, A = 8), thetat = 0.75)
  )
  expect_identical(attr(reversed, "design_check")$conditions, c("B", "A"))
  expect_equal(
    truth_of(reversed, "effect", "kappa_condition1"), log(8) - log(5),
    tolerance = 1e-12
  )
})

test_that("effect SDs set the cell SDs and correlations of the grid", {
  skip_if_no_bmm_model("mixture2p")
  s0 <- 0.3
  s1 <- 0.15
  x <- dc_run(
    withr::local_tempdir(),
    sds = c(kappa = s0, thetat = 0.5),
    effect_sds = c(kappa = s1, thetat = 0.2)
  )
  args <- attr(x, "design_check")$grid_args
  expect_equal(args$sds[["kappa_conditionA"]], s0, tolerance = 1e-12)
  expect_equal(
    args$sds[["kappa_conditionB"]], sqrt(0.1125),
    tolerance = 1e-12
  )
  expect_equal(
    args$cors["kappa_conditionA", "kappa_conditionB"], 0.3 / sqrt(0.1125),
    tolerance = 1e-12
  )
  expect_identical(args$cors["kappa_conditionA", "thetat_conditionB"], 0)
  expect_equal(truth_of(x, "sd", "kappa"), 0.30, tolerance = 1e-12)
  expect_equal(truth_of(x, "sd", "kappa_condition1"), 0.15, tolerance = 1e-12)

  three <- dc_run(
    withr::local_tempdir(),
    pars = list(kappa = c(A = 12, B = 9, C = 5), thetat = 0.75),
    sds = c(kappa = s0, thetat = 0.5),
    effect_sds = c(kappa = s1, thetat = 0.2)
  )
  for (term in c("kappa_condition1", "kappa_condition2")) {
    expect_equal(truth_of(three, "sd", term), 0.15,
      tolerance = 1e-12, label = term
    )
  }
})

test_that("the designs are crossed, fitted once each, and found again", {
  skip_if_no_bmm_model("mixture2p")
  dir <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  x <- dc_run(
    dir, mock,
    n_subjects = c(6, 8), n_trials = c(20, 40), reps = 3
  )
  expect_identical(nrow(attr(x, "cells")), 12L)
  expect_setequal(
    paste(attr(x, "cells")$n_subjects, attr(x, "cells")$n_trials),
    c("6 20", "8 20", "6 40", "8 40")
  )
  expect_identical(mock$calls$n, 13L)

  again <- grid_mock_fitter()
  y <- dc_run(
    dir, again,
    n_subjects = c(6, 8), n_trials = c(20, 40), reps = 3
  )
  expect_identical(again$calls$n, 0L)
  expect_identical(y$estimate, x$estimate)
  expect_identical(y$true_value, x$true_value)
})

test_that("the grid call it records fits nothing in the same directory", {
  skip_if_no_bmm_model("mixture2p")
  dir <- withr::local_tempdir()
  x <- dc_run(dir, reps = 2)
  mock <- grid_mock_fitter()
  direct <- suppressMessages(do.call(recovery_grid, c(
    list(model = dc_model(), dir = dir, .fitter = mock$fitter),
    attr(x, "design_check")$grid_args
  )))
  expect_identical(mock$calls$n, 0L)
  expect_identical(direct$true_value, x$true_value)
})

test_that("more replications fit only the new ones", {
  skip_if_no_bmm_model("mixture2p")
  dir <- withr::local_tempdir()
  x <- dc_run(dir, reps = 2)
  mock <- grid_mock_fitter()
  y <- dc_run(dir, mock, reps = 4)
  expect_identical(mock$calls$n, 2L)
  expect_identical(nrow(attr(y, "cells")), 4L)
  old <- y[y$replication %in% 1:2, ]
  expect_identical(old$true_value, x$true_value)
  expect_identical(old$estimate, x$estimate)
})

test_that("a model without a way to simulate stops before dir exists", {
  skip_if_not_installed("bmm")
  # a class neither an adapter nor bmm's simulate_data() knows, on every bmm
  toy <- stub_bmmodel(
    "a",
    links = list(a = "identity"), class = c("bmmodel", "toymodel")
  )
  expect_false(can_generate(toy))
  dir <- file.path(withr::local_tempdir(), "dc")
  mock <- grid_mock_fitter()
  err <- expect_error(
    dc_run(
      dir, mock,
      model = toy, pars = c(a = 1), sds = c(a = 0.3), effect_sds = NULL
    ),
    "toymodel",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "generator")
  expect_false(dir.exists(dir))
  expect_identical(mock$calls$n, 0L)
})

test_that("a model served by bmm's simulate_data() is run like any other", {
  skip_if_no_simulate_data()
  skip_if_not(
    "psychometric_function" %in% getNamespaceExports("bmm"),
    "the installed bmm has no psychometric_function()"
  )
  model <- bmm::psychometric_function(response = "y", intensity = "intensity")
  # no adapter: the route is what serves it
  expect_null(generator_for(model))
  expect_true(can_generate(model))
  dir <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  # `width` has a log link: the effect is given on the natural scale and
  # must come back on the link scale
  x <- dc_run(
    dir, mock,
    model = model,
    pars = list(
      midpoint = 0.3, width = c(A = 0.25, B = 0.4),
      guess = 0.15, lapse = 0.1
    ),
    sds = c(midpoint = 0, width = 0.3, guess = 0, lapse = 0),
    effect_sds = c(width = 0.2),
    trial_design = data.frame(intensity = rep(c(0, 0.2, 0.3, 0.4, 1), 4))
  )
  expect_s3_class(x, "bmmtools_design_check")
  expect_gt(mock$calls$n, 0L)
  sim <- readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))
  expect_identical(sim$generator, "bmm::simulate_data")
  expect_equal(
    truth_of(x, "effect", "width_condition1"), log(0.4) - log(0.25),
    tolerance = 1e-12
  )
})

test_that("each invalid argument stops with its name before dir exists", {
  skip_if_no_bmm_model("mixture2p")
  fixed_name <- names(dc_model()$fixed_parameters)[[1L]]
  fixed_pars <- c(kappa = 8, thetat = 0.75)
  fixed_pars[[fixed_name]] <- 0
  cases <- list(
    model = list(list(model = list(a = 1)), "model"),
    unnamed = list(list(pars = c(8, 0.75)), "pars"),
    missing = list(list(pars = c(kappa = 8), effect_sds = NULL), "thetat"),
    unknown = list(
      list(pars = c(kappa = 8, thetat = 0.75, foo = 1), effect_sds = NULL),
      "foo"
    ),
    fixed = list(list(pars = fixed_pars, effect_sds = NULL), fixed_name),
    not_number = list(list(pars = list(kappa = "a", thetat = 0.75)), "kappa"),
    one_condition = list(
      list(pars = list(kappa = c(A = 8), thetat = 0.75)), "two"
    ),
    other_names = list(
      list(pars = list(kappa = c(A = 8, B = 5), thetat = c(A = 0.7, C = 0.6))),
      "\"C\""
    ),
    condition_chars = list(
      list(pars = list(kappa = c(set_1 = 8, set_2 = 5), thetat = 0.75)),
      "set_1"
    ),
    log_domain = list(
      list(pars = list(kappa = c(A = 8, B = -1), thetat = 0.75)),
      "kappa\" in condition B"
    ),
    not_finite = list(
      list(pars = c(kappa = NA, thetat = 0.75), effect_sds = NULL), "kappa"
    ),
    infinite = list(
      list(pars = c(kappa = Inf, thetat = 0.75), effect_sds = NULL), "Inf"
    ),
    not_finite_condition = list(
      list(pars = list(kappa = c(A = 8, B = NA), thetat = 0.75)),
      "\"kappa\" in condition B"
    ),
    condition_col_no_conditions = list(
      list(
        pars = c(kappa = 8, thetat = 0.75), effect_sds = NULL,
        condition_col = 1
      ),
      "condition_col"
    ),
    dots_partial = list(list(sm = TRUE), "\"sm\""),
    logit_domain = list(
      list(pars = c(kappa = 8, thetat = 1.2), effect_sds = NULL), "logit"
    ),
    n_subjects = list(list(n_subjects = 2.5), "n_subjects"),
    n_trials_dup = list(list(n_trials = c(20, 20)), "n_trials"),
    sds_unnamed = list(list(sds = c(0.3, 0.5)), "sds"),
    sds_missing = list(list(sds = c(kappa = 0.3)), "thetat"),
    sds_unknown = list(list(sds = c(kappa = 0.3, thetat = 0.5, b = 1)), "b"),
    sds_negative = list(list(sds = c(kappa = -0.3, thetat = 0.5)), "sds"),
    sds_infinite = list(list(sds = c(kappa = Inf, thetat = 0.5)), "sds"),
    effect_sds_needed = list(list(effect_sds = NULL), "effect_sds"),
    effect_sds_no_conditions = list(
      list(pars = c(kappa = 8, thetat = 0.75)), "no conditions"
    ),
    effect_sds_unknown = list(
      list(effect_sds = c(kappa = 0.1, thetat = 0.1, b = 1)), "\"b\""
    ),
    effect_sds_zero = list(
      list(effect_sds = c(kappa = 0, thetat = 0.2)), "small positive"
    ),
    effect_sds_constant = list(
      list(
        sds = c(kappa = 0.3, thetat = 0),
        effect_sds = c(kappa = 0.1, thetat = 0.2)
      ),
      "thetat"
    ),
    reps = list(list(reps = 0), "reps"),
    dir = list(list(), "dir"),
    condition_col = list(list(condition_col = "1cond"), "condition_col"),
    dots = list(list(tasks = c("A", "B")), "tasks"),
    workers = list(list(workers = 2, seed = NULL), "seed")
  )
  for (name in names(cases)) {
    dir <- file.path(withr::local_tempdir(), "dc")
    mock <- grid_mock_fitter()
    args <- c(list(dir = dir, mock = mock), cases[[name]][[1L]])
    if (identical(name, "dir")) args$dir <- 1
    err <- expect_error(
      do.call(dc_run, args),
      cases[[name]][[2L]],
      fixed = TRUE, label = name
    )
    expect_false(dir.exists(dir), label = name)
    expect_identical(mock$calls$n, 0L, label = name)
  }
})

test_that("effect_sds, when missing, names the parameters that need one", {
  skip_if_no_bmm_model("mixture2p")
  err <- expect_error(
    dc_run(
      file.path(withr::local_tempdir(), "dc"),
      sds = c(kappa = 0.3, thetat = 0), effect_sds = NULL
    ),
    "effect_sds"
  )
  expect_match(conditionMessage(err), "kappa")
  expect_no_match(conditionMessage(err), "thetat")
})

test_that("a softmax group summing to 1 stops with the condition and the sum", {
  skip_if_no_bmm_model("mixture3p")
  model <- bmm::mixture3p(
    resp_error = "y", nt_features = paste0("nt", 1:2), set_size = 3
  )
  dir <- file.path(withr::local_tempdir(), "dc")
  err <- expect_error(dc_run(
    dir,
    model = model,
    pars = list(kappa = 8, thetat = c(A = 0.6, B = 0.6), thetant = 0.4),
    sds = c(kappa = 0.3, thetat = 0.2, thetant = 0.2),
    effect_sds = c(kappa = 0.1, thetat = 0.1, thetant = 0.1)
  ))
  expect_match(conditionMessage(err), "softmax")
  expect_match(conditionMessage(err), "condition A")
  expect_match(conditionMessage(err), "1", fixed = TRUE)
  expect_false(dir.exists(dir))
})

test_that("alternative parameters: exactly one of a pair", {
  skip_if_no_bmm_model("sdt_yn")
  model <- bmm::sdt_yn(response = "hits", stimulus = "stim", n_trials = "n")
  skip_if(is.null(model$alternative_parameters), "no alternatives")
  for (case in list(
    list(pars = c(d = 1.5, criterion = 0.2, bias = 0.1), match = "bias"),
    list(pars = c(d = 1.5), match = "criterion")
  )) {
    dir <- file.path(withr::local_tempdir(), "dc")
    expect_error(
      dc_run(
        dir,
        model = model, pars = case$pars,
        sds = c(d = 0.3), effect_sds = NULL
      ),
      case$match,
      label = case$match
    )
    expect_false(dir.exists(dir))
  }
})

test_that("the result records what was asked and how it was run", {
  skip_if_no_bmm_model("mixture2p")
  x <- dc_run(withr::local_tempdir())
  echo <- attr(x, "design_check")
  expect_identical(echo$version, 1L)
  expect_identical(echo$model$class, class(dc_model()))
  expect_type(echo$model$bmm, "character")
  expect_identical(echo$pars, dc_two)
  expect_s3_class(echo$link_pars, "data.frame")
  expect_named(
    echo$link_pars,
    c("parameter", "condition", "link", "natural", "link_value")
  )
  expect_identical(echo$sds, c(kappa = 0.3, thetat = 0.5))
  expect_identical(echo$effect_sds, c(kappa = 0.15, thetat = 0.2))
  expect_identical(echo$conditions, c("A", "B"))
  expect_identical(echo$condition_col, "condition")
  expect_identical(echo$n_subjects, 6L)
  expect_identical(echo$n_trials, 20L)
  expect_identical(echo$reps, 1L)
  expect_identical(echo$seed, 11)
  expect_identical(echo$prior, "bmm default")
  expect_identical(echo$fit, "sampling")
  expect_type(echo$grid_args, "list")
  expect_false(any(c("model", "dir", ".fitter") %in% names(echo$grid_args)))
})

test_that("the result is a recovery object the grid's tools accept", {
  skip_if_no_bmm_model("mixture2p")
  skip_if_not_installed("ggplot2")
  x <- dc_run(withr::local_tempdir(), n_subjects = c(6, 8), reps = 2)
  expect_identical(
    class(x),
    c(
      "bmmtools_design_check", "bmmtools_recovery", "tbl_df", "tbl",
      "data.frame"
    )
  )
  # a grid's summary leads with its design columns
  expect_named(
    summary(x),
    c("condition", "n_subjects", "n_trials", recovery_summary_columns())
  )
  expect_s3_class(
    smallest_design(
      x,
      target = c(detected = 0.5), along = "n_subjects", by = NULL
    ),
    "data.frame"
  )
  expect_s3_class(
    plot_design(
      x,
      level = "effect", metric = "detected", x_axis = "n_subjects",
      color_by = "n_trials"
    ),
    "ggplot"
  )
  kept <- dplyr::filter(x, level == "effect")
  expect_s3_class(kept, "bmmtools_design_check")
  expect_identical(attr(kept, "design_check"), attr(x, "design_check"))
})

test_that("the cost message counts the fits and claims none as stored", {
  skip_if_no_bmm_model("mixture2p")
  withr::local_options(cli.width = 1000)
  dir <- withr::local_tempdir()
  run <- function(reps = 3, ...) {
    msgs <- character()
    withCallingHandlers(
      dc_run_loud(
        dir,
        n_subjects = c(6, 8), n_trials = c(20, 40), reps = reps, ...
      ),
      bmmtools_design_check_message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
      }
    )
    msgs
  }
  dc_run_loud <- function(dir, ...) {
    withCallingHandlers(
      do.call(design_check, dc_args(dir, grid_mock_fitter(), ...)),
      message = function(m) {
        if (!inherits(m, "bmmtools_design_check_message")) {
          invokeRestart("muffleMessage")
        }
      }
    )
  }
  first <- suppressMessages(run())
  expect_length(first, 2L)
  expect_match(first[[1L]], "12 fits", fixed = TRUE)
  expect_match(first[[2L]], "first replication took", fixed = TRUE)

  # other sampler settings refit every cell, so the files in `dir` say
  # nothing about what will be reused, and no message may count them
  changed <- suppressMessages(run(iter = 500))
  expect_match(changed[[2L]], "The other 8 fits need about", fixed = TRUE)
  expect_no_match(
    changed, "of them (is|are) already stored|replications are already stored"
  )

  single <- suppressMessages(run(reps = 1))
  expect_length(single, 1L)

  expect_no_message(
    suppressMessages(
      dc_run_loud(withr::local_tempdir(), reps = 2),
      classes = "bmmtools_design_check_message"
    ),
    class = "bmmtools_design_check_message"
  )
})

test_that("the projection names its unit by the size of the time", {
  cases <- list(
    list(first = 45, unit = "45 seconds"),
    list(first = 30 * 60, unit = "30 minutes"),
    list(first = 5 * 3600, unit = "5 hours")
  )
  for (case in cases) {
    text <- design_projection(case$first, later = 1L)
    expect_match(text, paste("about", case$unit),
      fixed = TRUE,
      label = case$unit
    )
    expect_match(text, "one fit at a time", fixed = TRUE, label = case$unit)
  }
  expect_identical(
    design_projection(c(NA_real_, NA_real_), later = 1L),
    "No fit time was recorded, so no estimate can be given."
  )
  # a design whose first fit failed: the time reported is the one measured,
  # and the estimate counts the failed design at the mean of the others,
  # 40 + 40 seconds for one more replication
  partial <- design_projection(c(40, NA_real_), later = 1L)
  expect_match(
    partial,
    paste(
      "The first replication took 40 seconds of fitting on the 1 fit",
      "that recorded a time."
    ),
    fixed = TRUE
  )
  expect_match(partial, "The other 2 fits need about 80 seconds", fixed = TRUE)
  expect_match(
    design_projection(c(40, 20), later = 1L),
    "The first replication took 60 seconds of fitting. The other",
    fixed = TRUE
  )
  expect_no_match(
    design_projection(45, later = 1L, parallel = TRUE),
    "one fit at a time"
  )
})

test_that("a seed gives the same data and leaves the session's RNG alone", {
  skip_if_no_bmm_model("mixture2p")
  dirs <- c(withr::local_tempdir(), withr::local_tempdir())
  for (dir in dirs) dc_run(dir, seed = 5)
  sims <- lapply(dirs, function(dir) {
    readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))$data
  })
  expect_identical(sims[[1L]], sims[[2L]])

  withr::local_seed(1)
  kind <- RNGkind()
  state <- .Random.seed
  expect_s3_class(
    dc_run(withr::local_tempdir(), seed = 5), "bmmtools_design_check"
  )
  expect_identical(RNGkind(), kind)
  expect_identical(.Random.seed, state)
  expect_s3_class(
    dc_run(withr::local_tempdir(), seed = NULL),
    "bmmtools_design_check"
  )
})

test_that("a softmax weight unchanged on the natural scale has a link effect", {
  skip_if_no_bmm_model("mixture3p")
  model <- bmm::mixture3p(
    resp_error = "y", nt_features = paste0("nt", 1:2), set_size = 3
  )
  x <- dc_run(
    withr::local_tempdir(),
    model = model,
    pars = list(kappa = 8, thetat = c(A = 0.6, B = 0.5), thetant = 0.2),
    sds = c(kappa = 0.3, thetat = 0.2, thetant = 0.2),
    effect_sds = c(kappa = 0.1, thetat = 0.1, thetant = 0.1),
    trial_design = data.frame(nt1 = rep(2, 20), nt2 = rep(-2, 20))
  )
  expect_equal(
    truth_of(x, "effect", "thetant_condition1"),
    log(0.2 / 0.3) - log(0.2 / 0.2),
    tolerance = 1e-12
  )
  expect_equal(
    truth_of(x, "effect", "thetat_condition1"),
    log(0.5 / 0.3) - log(0.6 / 0.2),
    tolerance = 1e-12
  )
})

test_that("other values in the same dir stop and point to a new dir", {
  skip_if_no_bmm_model("mixture2p")
  dir <- withr::local_tempdir()
  dc_run(dir)
  err <- expect_error(
    dc_run(dir, pars = list(kappa = c(A = 9, B = 5), thetat = 0.75)),
    class = "bmmtools_stale_cells"
  )
  expect_match(conditionMessage(err), "new `dir`", fixed = TRUE)
  expect_no_match(conditionMessage(err), "refit")
})

test_that("under bmm's defaults the prior of each effect is recorded", {
  skip_if_no_bmm_model("mixture2p")
  skip_if_not(
    "default_prior" %in% getNamespaceExports("bmm"),
    "bmm does not export default_prior()"
  )
  dir <- withr::local_tempdir()
  x <- dc_run(dir)
  # bmm's own answer for the formula the fits used, on the data of a cell
  sim <- readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))
  formula <- bmm::bmf(
    kappa ~ 1 + condition + (1 + condition || id),
    thetat ~ 1 + condition + (1 + condition || id)
  )
  priors <- as.data.frame(bmm::default_prior(formula, sim$data, dc_model()))
  expected <- vapply(c("kappa", "thetat"), function(p) {
    owner <- priors$nlpar %in% p | priors$dpar %in% p
    general <- priors$class == "b" & priors$coef == ""
    rows <- priors[owner & general & nzchar(priors$prior), ]
    rows$prior[[1L]]
  }, character(1))
  expect_identical(attr(x, "design_check")$effect_priors, expected)

  given <- dc_run(
    withr::local_tempdir(),
    prior = bmm::default_prior(formula, sim$data, dc_model())
  )
  expect_null(attr(given, "design_check")$effect_priors)
})
