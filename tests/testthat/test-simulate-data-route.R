# A model no adapter takes is simulated by bmm's own simulate_data() where the
# installed bmm exports it. The order is: the user's `generator`, the adapter,
# bmm's function, then a refusal. Tests that need only what the engine hands
# bmm use a stand-in for the function (helper-route.R) and run on every bmm;
# the rest need a bmm that exports it and skip elsewhere.

route_stub <- function(class = "toy", other_vars = list()) {
  stub_bmmodel(
    c("a", "b"),
    links = list(a = "log", b = "logit"),
    resp_vars = list(response = "y"),
    other_vars = other_vars,
    class = class
  )
}

# Route available, with `fake` standing in for bmm's function.
local_fake_route <- function(fake, env = parent.frame()) {
  testthat::local_mocked_bindings(
    simulate_data_available = function(model) TRUE,
    bmm_simulate_data = function() fake$fn,
    .env = env
  )
}

test_that("a given generator is used and bmm's function is never reached", {
  testthat::local_mocked_bindings(
    simulate_data_available = function(model) TRUE,
    bmm_simulate_data = function() stop("bmm's function was reached")
  )
  own <- function(pars, n_trials, model) data.frame(y = seq_len(n_trials))
  sim <- simulate_recovery(
    route_stub(), c(a = 1, b = 0),
    n_subjects = 2, n_trials = 3, generator = own, seed = 1
  )
  expect_identical(sim$generator, "user")
  expect_identical(nrow(sim$data), 6L)
})

test_that("an adapter model keeps its adapter where bmm could simulate it", {
  skip_if_no_bmm_model("mixture2p")
  testthat::local_mocked_bindings(
    simulate_data_available = function(model) TRUE,
    bmm_simulate_data = function() stop("bmm's function was reached")
  )
  sim <- simulate_recovery(
    bmm::mixture2p("y"), c(kappa = log(8), thetat = stats::qlogis(0.75)),
    n_subjects = 2, n_trials = 5, seed = 1
  )
  expect_identical(sim$generator, "adapter:mixture2p")
})

test_that("a model fitted to one row per trial is not given a count adapter", {
  fake <- fake_simulate_data()
  local_fake_route(fake)
  rows <- route_stub("sdt_yn", other_vars = list(trial_level = TRUE))
  sim <- simulate_recovery(
    rows, c(a = 1, b = 0),
    n_subjects = 1, n_trials = 3, seed = 1
  )
  expect_identical(sim$generator, "bmm::simulate_data")
})

test_that("bmm gets the subject's link-scale values and its own design rows", {
  fake <- fake_simulate_data(reads = "x")
  local_fake_route(fake)
  design <- data.frame(
    id = rep(1:2, each = 3), x = c(10, 11, 12, 20, 21, 22)
  )
  sim <- simulate_recovery(
    route_stub(), c(a = 1.5, b = -0.3),
    n_subjects = 2, n_trials = 3, trial_design = design, seed = 1
  )
  calls <- fake$seen$calls
  expect_length(calls, 2L)
  for (i in 1:2) {
    # log and logit links: a conversion would not leave 1.5 and -0.3
    expect_identical(calls[[i]]$pars, list(a = 1.5, b = -0.3))
    expect_identical(calls[[i]]$scale, "link")
    expect_identical(calls[[i]]$design$x, design$x[design$id == i])
    expect_false("id" %in% names(calls[[i]]$design))
  }
  expect_identical(sim$trial_design_columns, "x")
  expect_named(sim$data, c("id", "x", "y"))
  expect_identical(sim$data$x, design$x)

  # without a design bmm is told how many rows
  fake_none <- fake_simulate_data()
  local_fake_route(fake_none)
  none <- simulate_recovery(
    route_stub(), c(a = 1.5, b = -0.3),
    n_subjects = 1, n_trials = 4, seed = 1
  )
  expect_null(fake_none$seen$calls[[1L]]$design)
  expect_identical(fake_none$seen$calls[[1L]]$n_trials, 4L)
  expect_identical(nrow(none$data), 4L)
})

test_that("bmm's frame is not bound a second time, and every task is a call", {
  fake <- fake_simulate_data()
  local_fake_route(fake)
  sim <- simulate_recovery(
    route_stub(), c(a = 1, b = 0),
    n_subjects = 2, n_trials = 3, tasks = c("1", "2"), seed = 1
  )
  expect_length(fake$seen$calls, 4L)
  expect_named(sim$data, c("id", "task", "y"))
  expect_identical(nrow(sim$data), 12L)
})

test_that("a design row bmm drops is reported with the rows it dropped", {
  fake <- fake_simulate_data(drop = c(2L, 3L))
  local_fake_route(fake)
  expect_error(
    simulate_recovery(
      route_stub(), c(a = 1, b = 0),
      n_subjects = 1, n_trials = 5, seed = 1
    ),
    "returned 3 rows for a design of 5.*dropped rows 2 and 3"
  )
})

test_that("a design column bmm leaves out is refused by name", {
  design <- data.frame(
    id = rep(1:2, each = 3), x = c(10, 11, 12, 20, 21, 22),
    z = rep(c("a", "b", "c"), 2)
  )
  inner <- fake_simulate_data()$fn
  dropping <- list(fn = function(model, pars, design = NULL, ...) {
    out <- inner(model, pars, design = design, ...)
    out[setdiff(names(out), "z")]
  })
  local_fake_route(dropping)
  err <- expect_error(
    simulate_recovery(
      route_stub(), c(a = 1, b = 0),
      n_subjects = 2, n_trials = 3, trial_design = design, seed = 1
    ),
    "returned no column"
  )
  expect_match(conditionMessage(err), "returned no column \"z\"", fixed = TRUE)
  expect_false(grepl("\\bx\\b", conditionMessage(err)))

  # two missing columns are both named, in the plural
  dropping_two <- list(fn = function(model, pars, design = NULL, ...) {
    out <- inner(model, pars, design = design, ...)
    out[setdiff(names(out), c("x", "z"))]
  })
  local_fake_route(dropping_two)
  err_two <- expect_error(
    simulate_recovery(
      route_stub(), c(a = 1, b = 0),
      n_subjects = 2, n_trials = 3, trial_design = design, seed = 1
    ),
    "returned no columns"
  )
  expect_match(conditionMessage(err_two), "\"x\" and \"z\"", fixed = TRUE)

  # a result that keeps every design column passes
  local_fake_route(fake_simulate_data())
  sim <- simulate_recovery(
    route_stub(), c(a = 1, b = 0),
    n_subjects = 2, n_trials = 3, trial_design = design, seed = 1
  )
  expect_true(all(c("x", "z", "y") %in% names(sim$data)))
})

test_that("a column bmm adds under the task column's name is refused", {
  fake <- fake_simulate_data(adds = c("y", "task"))
  local_fake_route(fake)
  expect_error(
    simulate_recovery(
      route_stub(), c(a = 1, b = 0),
      n_subjects = 1, n_trials = 3, tasks = c("1", "2"), seed = 1
    ),
    "task column"
  )
})

test_that("a formula is refused for a model bmm simulates", {
  skip_if_not_installed("bmm")
  fake <- fake_simulate_data()
  local_fake_route(fake)
  expect_error(
    simulate_recovery(
      route_stub(), c(a = 1, b = 0),
      n_subjects = 1, n_trials = 3,
      formula = bmm::bmf(a ~ 1, b ~ 1), seed = 1
    ),
    "reads no formula"
  )
})

test_that("a model no route reaches is refused with the way out named", {
  # bmm exports the function and has no method for this class
  skip_if_not_installed("bmm")
  local_simulate_data_export(TRUE)
  err <- expect_error(
    simulate_recovery(
      route_stub(), c(a = 1, b = 0),
      n_subjects = 1, n_trials = 3
    ),
    "No generator is known for a model of class"
  )
  expect_match(conditionMessage(err), "has no method for this model")
  expect_match(conditionMessage(err), "Supply `generator`", fixed = TRUE)
  expect_no_match(conditionMessage(err), "later bmmtools")

  local_simulate_data_export(FALSE)
  err <- expect_error(
    simulate_recovery(
      route_stub(), c(a = 1, b = 0),
      n_subjects = 1, n_trials = 3
    ),
    "No generator is known for a model of class"
  )
  expect_match(conditionMessage(err), "does not export `simulate_data()`",
    fixed = TRUE
  )
  expect_no_match(conditionMessage(err), "later bmmtools")
})

test_that("without bmm's export every route model is refused as before", {
  local_simulate_data_export(FALSE)
  for (key in c("mpt", "sdt_cdp", "sdt_rating_standard")) {
    model <- route_case_model(route_cases()[[key]])
    err <- expect_error(
      simulate_recovery(
        model, route_cases()[[key]]$pars,
        n_subjects = 1, n_trials = route_cases()[[key]]$n,
        trial_design = route_cases()[[key]]$design
      ),
      "No generator is known for a model of class",
      info = key
    )
    expect_match(conditionMessage(err), "Supply `generator`", fixed = TRUE)
    expect_match(conditionMessage(err), "does not export", info = key)
  }
})

# where bmm exports simulate_data() ------------------------------------------

test_that("the engine's data equal a direct call under one seed", {
  skip_if_no_simulate_data()
  for (key in names(route_cases())) {
    case <- route_cases()[[key]]
    model <- route_case_model(case)
    sim <- simulate_recovery(
      model, case$pars,
      n_subjects = 1, n_trials = case$n, trial_design = case$design,
      seed = 77
    )
    expect_identical(sim$generator, "bmm::simulate_data", info = key)
    direct <- withr::with_seed(
      77,
      bmm::simulate_data(
        model, as.list(case$pars), case$design,
        n_trials = if (is.null(case$design)) case$n
      )
    )
    for (column in names(direct)) {
      # identical(): the values and their storage type
      expect_identical(
        sim$data[[column]], direct[[column]],
        info = paste(key, column)
      )
    }
  }
})

test_that("bmm accepts the data of several subjects with varying parameters", {
  skip_if_no_simulate_data()
  for (key in names(route_cases())) {
    case <- route_cases()[[key]]
    model <- route_case_model(case)
    free <- model_parameters(model, names(case$pars))$free
    sim <- simulate_recovery(
      model, case$pars,
      n_subjects = 2, n_trials = case$n, trial_design = case$design,
      sds = stats::setNames(rep(0.1, length(free)), free), seed = 5
    )
    formula <- recovery_formula(model, pars = case$pars)
    expect_no_error(bmm::check_data(model, sim$data, formula))
  }
})

test_that("a seed makes the route's data repeatable and leaves the stream", {
  skip_if_no_simulate_data()
  case <- route_cases()[["psychometric_function"]]
  model <- route_case_model(case)
  draw <- function(seed) {
    simulate_recovery(
      model, case$pars,
      n_subjects = 2, n_trials = case$n, trial_design = case$design,
      seed = seed
    )$data
  }
  expect_identical(draw(3), draw(3))
  expect_false(identical(draw(3), draw(4)))

  withr::local_seed(10)
  before <- .Random.seed
  draw(3)
  expect_identical(.Random.seed, before)
  draw(NULL)
  expect_false(identical(.Random.seed, before))
})

test_that("a design is a data frame, an id-keyed one or a function", {
  skip_if_no_simulate_data()
  case <- route_cases()[["psychometric_function"]]
  model <- route_case_model(case)
  intensity <- case$design$intensity
  keyed <- data.frame(id = rep(1:2, each = 30), intensity = rep(intensity, 2))
  designs <- list(
    frame = case$design,
    keyed = keyed,
    "function" = function(n_trials) {
      data.frame(intensity = intensity[seq_len(n_trials)])
    }
  )
  for (name in names(designs)) {
    sim <- simulate_recovery(
      model, case$pars,
      n_subjects = 2, n_trials = 30,
      trial_design = designs[[name]], seed = 1
    )
    expect_identical(nrow(sim$data), 60L, info = name)
    expect_identical(sim$trial_design_columns, "intensity", info = name)
  }
  tasks <- simulate_recovery(
    model, case$pars,
    n_subjects = 2, n_trials = 30, trial_design = case$design,
    tasks = c("1", "2"), seed = 1
  )
  expect_identical(nrow(tasks$data), 120L)
  expect_true("midpoint_task2" %in% tasks$truth$population$term)
})

test_that("bmm's refusal is raised under a header that names the call", {
  skip_if_no_simulate_data()
  case <- route_cases()[["psychometric_function"]]
  model <- route_case_model(case)
  for (design in list(data.frame(x = 1:30), NULL)) {
    err <- expect_error(
      simulate_recovery(
        model, case$pars,
        n_subjects = 1, n_trials = 30, trial_design = design
      ),
      "bmm::simulate_data"
    )
    expect_match(conditionMessage(err$parent), "intensity")
  }
})

test_that("bmm redraws a design column that has a response column's name", {
  skip_if_no_simulate_data()
  # what sbc() relies on: it hands bmm the data it fitted, responses included
  for (key in c("mpt+trial_rows", "sdt_cdp", "psychometric_function")) {
    case <- route_cases()[[key]]
    model <- route_case_model(case)
    responses <- list(
      "mpt+trial_rows" = "resp",
      sdt_cdp = c("new1", "new2", "know3", "know4", "remember3", "remember4"),
      psychometric_function = "y"
    )[[key]]
    design <- case$design
    for (response in responses) {
      design[[response]] <- if (key == "mpt+trial_rows") "none" else -1L
    }
    out <- withr::with_seed(
      2, bmm::simulate_data(model, as.list(case$pars), design)
    )
    expect_identical(names(out), names(design), info = key)
    for (response in responses) {
      expect_false(identical(out[[response]], design[[response]]), info = key)
    }
  }
})

test_that("a grid of a route model runs and reads its cells on a rerun", {
  skip_if_no_simulate_data()
  case <- route_cases()[["psychometric_function"]]
  model <- route_case_model(case)
  run <- function(dir, mock, ...) {
    recovery_grid(
      model,
      grid = data.frame(n_subjects = 3L, n_trials = 30L),
      pars = case$pars, sds = c(midpoint = 0.1),
      trial_design = case$design,
      dir = dir, reps = 2, seed = 3, preflight = FALSE, ...,
      .fitter = mock$fitter
    )
  }
  dir <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  out <- suppressMessages(run(dir, mock))
  expect_s3_class(out, "bmmtools_recovery")
  sims <- list.files(dir, "sim", recursive = TRUE, full.names = TRUE)
  expect_length(sims, 2L)
  stored <- lapply(sims, readRDS)
  expect_identical(
    vapply(stored, function(s) s$generator, character(1)),
    rep("bmm::simulate_data", 2L)
  )
  fits <- mock$calls$n

  # the same call again: nothing differs, nothing is fitted or simulated
  messages <- character()
  withCallingHandlers(
    run(dir, mock),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_false(any(grepl("differ", messages)))
  expect_identical(mock$calls$n, fits)
  expect_identical(lapply(sims, readRDS), stored)
})

test_that("a grid stored under a user generator does not mix with the route", {
  skip_if_no_simulate_data()
  case <- route_cases()[["psychometric_function"]]
  model <- route_case_model(case)
  own <- function(pars, n_trials, model, trial_design) {
    data.frame(y = rep(0L, n_trials))
  }
  run <- function(dir, mock, ...) {
    recovery_grid(
      model,
      grid = data.frame(n_subjects = 3L, n_trials = 30L),
      pars = case$pars, trial_design = case$design,
      dir = dir, reps = 1, seed = 3, preflight = FALSE, ...,
      .fitter = mock$fitter
    )
  }
  dir <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  suppressMessages(run(dir, mock, generator = own))
  fits <- mock$calls$n

  err <- expect_error(
    suppressMessages(run(dir, mock)),
    class = "bmmtools_stale_cells"
  )
  expect_identical(err$stale$fields, list("generator"))
  expect_identical(mock$calls$n, fits)

  # and the other way round
  dir <- withr::local_tempdir()
  suppressMessages(run(dir, mock))
  err <- expect_error(
    suppressMessages(run(dir, mock, generator = own)),
    class = "bmmtools_stale_cells"
  )
  expect_identical(err$stale$fields, list("generator"))
})

test_that("a grid of an adapter model is read back unchanged on a rerun", {
  skip_if_no_bmm_model("mixture2p")
  local_simulate_data_export(TRUE)
  dir <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  run <- function() {
    suppressMessages(recovery_grid(
      bmm::mixture2p("y"),
      grid = data.frame(n_subjects = 3L, n_trials = 10L),
      pars = c(kappa = log(8), thetat = stats::qlogis(0.75)),
      dir = dir, reps = 1, seed = 3, preflight = FALSE,
      .fitter = mock$fitter
    ))
  }
  run()
  fits <- mock$calls$n
  expect_no_error(run())
  expect_identical(mock$calls$n, fits)
})

test_that("a model plans and validates by object where bmm simulates it", {
  skip_if_no_simulate_data()
  for (key in c("psychometric_function", "mixture2p_slot")) {
    case <- route_cases()[[key]]
    model <- route_case_model(case)
    expect_s3_class(
      validation_plan(model, pars = case$pars, seed = 1),
      "bmmtools_validation_plan"
    )
  }
})
