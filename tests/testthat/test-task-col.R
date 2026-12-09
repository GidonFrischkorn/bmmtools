invalid_task_cols <- list(
  reserved_if = "if", reserved_na = "NA", reserved_true = "TRUE",
  underscore = "my_task", dot = "a.b", leading_digit = "1a", empty = "",
  missing_value = NA_character_, number = 1, two_names = c("a", "b")
)
valid_task_cols <- c("task", "cond2", "G")

test_that("simulate_recovery() refuses an invalid task_col first and names it", {
  skip_if_no_bmm_model("mixture2p")
  model <- bmm::mixture2p(resp_error = "y")
  generator <- function(pars, n_trials, model) {
    data.frame(y = 0, kappa_seen = pars$kappa, thetat_seen = pars$thetat)
  }
  run <- function(task_col) {
    pars <- c(kappa = log(8), log(4), thetat = 0.5)
    names(pars)[2] <- paste0("kappa_", task_col[1], "2")
    simulate_recovery(
      model, pars,
      n_subjects = 2, n_trials = 1, generator = generator,
      tasks = c("1", "2"), task_col = task_col
    )
  }
  for (case in names(invalid_task_cols)) {
    expect_error(
      run(invalid_task_cols[[case]]), "`task_col` must be a single syntactic",
      fixed = TRUE, info = case
    )
  }
  expect_error(run("if"), "\"if\"", fixed = TRUE)
  for (col in valid_task_cols) {
    expect_no_error(run(col))
  }
})

test_that("recovery_formula() refuses the same task_col values", {
  skip_if_no_bmm_model("mixture2p")
  model <- bmm::mixture2p(resp_error = "y")
  for (case in names(invalid_task_cols)) {
    expect_error(
      recovery_formula(model, task_col = invalid_task_cols[[case]]),
      "task_col",
      info = case
    )
  }
  for (col in valid_task_cols) {
    expect_no_error(recovery_formula(model, task_col = col))
  }
})

test_that("recovery_grid() refuses an invalid task_col before writing anything", {
  skip_if_no_bmm_model("mixture2p")
  model <- bmm::mixture2p(resp_error = "y")
  generator <- function(pars, n_trials, model) {
    data.frame(y = 0)
  }
  for (case in names(invalid_task_cols)) {
    dir <- withr::local_tempdir()
    expect_error(
      suppressMessages(recovery_grid(
        model,
        grid = small_grid(), reps = 1L,
        pars = c(kappa = log(8), kappa_task2 = log(4), thetat = 0.5),
        generator = generator, tasks = c("1", "2"),
        task_col = invalid_task_cols[[case]],
        dir = dir, seed = 1, preflight = FALSE,
        .fitter = grid_mock_fitter()$fitter
      )),
      "task_col",
      info = case
    )
    expect_false(file.exists(file.path(dir, "grid.rds")), info = case)
  }
})
