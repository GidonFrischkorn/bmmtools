# The verdicts judged from a reference design upward: the plan's reference
# design, the criteria stored only when set, the computation and recovery
# rows, and what changing them reruns.

test_that("the reference design is the grid's second number of trials", {
  grids <- list(
    three = list(trials = c(30L, 100L, 300L), want = 100L),
    two = list(trials = c(10L, 20L), want = 20L),
    one = list(trials = 50L, want = 50L),
    unsorted = list(trials = c(300L, 30L, 100L), want = 100L)
  )
  for (case in names(grids)) {
    trials <- grids[[case]]$trials
    plan <- validation_plan(
      gating_model(),
      grid = data.frame(n_subjects = 20L, n_trials = trials), seed = 1
    )
    expect_null(plan[["reference_trials"]])
    expect_identical(
      resolve_reference_trials(plan), grids[[case]]$want,
      info = case
    )
  }
  plan <- validation_plan(gating_model(), reference_trials = 300, seed = 1)
  expect_identical(plan[["reference_trials"]], 300L)
  expect_identical(resolve_reference_trials(plan), 300L)
})

test_that("a reference off the grid, or a reason without one, is refused", {
  refused <- list(
    list(args = list(reference_trials = 50), error = "30, 100, and 300"),
    list(args = list(reference_trials = 100.5), error = "not 100.5"),
    list(args = list(reference_trials = "100"), error = "a string"),
    list(
      args = list(reference_trials = c(100, 300)), error = "reference_trials"
    ),
    list(
      args = list(reference_trials_reason = "the smallest design is noisy"),
      error = "reference_trials_reason"
    ),
    list(
      args = list(reference_trials = 100, reference_trials_reason = "why"),
      error = "is 100, the default"
    ),
    list(
      args = list(reference_trials = 300, reference_trials_reason = ""),
      error = "blank string"
    )
  )
  for (case in refused) {
    expect_error(
      rlang::exec(validation_plan, gating_model(), !!!case$args, seed = 1),
      case$error,
      fixed = TRUE, info = case$error
    )
  }
})

test_that("the new settings are stored only off their defaults, outside keys", {
  plan <- validation_plan(gating_model(), seed = 1)
  keys <- all_stage_keys(plan)
  # each at its default and off it; the default grid's reference is 100
  cases <- list(
    bias_z_max = list(
      at = list(criteria = list(bias_z_max = 0.5)),
      off = list(criteria = list(bias_z_max = 0.3)), field = "criteria"
    ),
    subject_coverage_min = list(
      at = list(criteria = list(subject_coverage_min = 0.9)),
      off = list(criteria = list(subject_coverage_min = 0.8)),
      field = "criteria"
    ),
    reps_min = list(
      at = list(criteria = list(reps_min = 10)),
      off = list(criteria = list(reps_min = 5)), field = "criteria"
    ),
    sbc_flagged_fits_max = list(
      at = list(criteria = list(sbc_flagged_fits_max = 0.05)),
      off = list(criteria = list(sbc_flagged_fits_max = 0)),
      field = "criteria"
    ),
    reference_trials = list(
      at = list(reference_trials = 100),
      off = list(reference_trials = 300), field = NULL
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    at <- rlang::exec(validation_plan, gating_model(), !!!case$at, seed = 1)
    off <- rlang::exec(validation_plan, gating_model(), !!!case$off, seed = 1)
    stored_in <- function(p) {
      if (is.null(case$field)) names(p) else names(p[[case$field]])
    }
    expect_false(name %in% stored_in(at), info = name)
    expect_true(name %in% stored_in(off), info = name)
    expect_identical(at$hash, plan$hash, info = name)
    expect_false(identical(off$hash, plan$hash), info = name)
    expect_identical(all_stage_keys(at), keys, info = name)
    expect_identical(all_stage_keys(off), keys, info = name)
  }
  # the reason is prose: stored, and read by neither the hash nor a key
  reasoned <- validation_plan(gating_model(),
    reference_trials = 300,
    reference_trials_reason = "the smallest design is under the floor",
    seed = 1
  )
  bare <- validation_plan(gating_model(), reference_trials = 300, seed = 1)
  expect_identical(
    reasoned$reference_trials_reason, "the smallest design is under the floor"
  )
  expect_identical(reasoned$hash, bare$hash)
  expect_identical(all_stage_keys(reasoned), keys)
})

test_that("the data requirements key reads only the read-off's criteria", {
  plan <- validation_plan(gating_model(), seed = 1)
  key <- function(criteria) {
    p <- validation_plan(gating_model(), criteria = criteria, seed = 1)
    all_stage_keys(p)[["data_requirements"]]
  }
  unread <- list(
    list(z_mean_max = 1), list(contraction_min = 0.1),
    list(bias_z_max = 0.2), list(sbc_flagged_fits_max = 0),
    list(convergence_rate_min = 0.9), list(coverage_alpha = 0.01)
  )
  for (criteria in unread) {
    expect_identical(
      key(criteria), all_stage_keys(plan)[["data_requirements"]],
      info = names(criteria)
    )
  }
  read_offs <- list(list(read_off_r_low = 0.7), list(read_off_n_subjects = 20))
  for (criteria in read_offs) {
    expect_false(
      identical(key(criteria), all_stage_keys(plan)[["data_requirements"]]),
      info = names(criteria)
    )
  }
})

# A result whose only stage is the computation, over the cells of the
# standard grid: 6 designs by 10 replications, 40 cells at 100 trials and
# above. Every cell passes unless `edit` changes it.
computation_result <- function(edit = identity, convergence = NULL) {
  plan <- validation_plan(gating_model(), convergence = convergence, seed = 1)
  grid <- plan$grid
  cells <- tibble::tibble(
    condition = rep(sprintf("row-%d", seq_len(nrow(grid))), each = 10L),
    replication = rep(seq_len(10L), times = nrow(grid)),
    n_trials = rep(grid$n_trials, each = 10L),
    status = "ok", converged = TRUE, max_rhat = 1.01, min_ess_bulk = 1000,
    min_ess_tail = 1000, n_divergent = 0L
  )
  structure(
    list(
      plan = plan,
      stages = tibble::tibble(
        stage = "computation", title = "Computation", required = TRUE,
        status = "ok", message = NA_character_
      ),
      recovery = structure(tibble::tibble(), cells = edit(cells))
    ),
    class = "bmmtools_validation"
  )
}

# the first `n` cells at 100 trials and above, or below
at_reference <- function(cells, n) which(cells$n_trials >= 100L)[seq_len(n)]
below_reference <- function(cells, n) which(cells$n_trials < 100L)[seq_len(n)]

test_that("computation counts Rhat and divergences from the reference up", {
  cases <- list(
    none = list(edit = identity, value = 1, note = "40 of 40"),
    two_rhat = list(
      edit = function(cells) {
        cells$max_rhat[at_reference(cells, 2L)] <- 1.06
        cells
      },
      value = 38 / 40, pass = TRUE, note = "38 of 40"
    ),
    rhat_divergent_error = list(
      edit = function(cells) {
        at <- at_reference(cells, 3L)
        cells$max_rhat[at[[1L]]] <- 1.06
        cells$n_divergent[at[[2L]]] <- 11L
        cells$status[at[[3L]]] <- "error"
        cells$converged[at[[3L]]] <- NA
        cells$max_rhat[at[[3L]]] <- NA
        cells
      },
      value = 37 / 40, pass = FALSE, note = "37 of 40"
    ),
    # ten divergences are at the bar, not over it
    ten_divergent = list(
      edit = function(cells) {
        cells$n_divergent[at_reference(cells, 3L)] <- 10L
        cells
      },
      value = 1, note = "40 of 40"
    ),
    ess_only = list(
      edit = function(cells) {
        at <- at_reference(cells, 5L)
        cells$min_ess_bulk[at] <- 100
        cells$converged[at] <- FALSE
        cells
      },
      value = 1,
      note = paste(
        "40 of 40 fits at 100 trials and above pass; 5 of them have a low",
        "effective sample size, reported, not judged"
      )
    ),
    below_reference = list(
      edit = function(cells) {
        at <- below_reference(cells, 10L)
        cells$max_rhat[at] <- 2
        cells$converged[at] <- FALSE
        cells
      },
      value = 1, note = "40 of 40"
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    row <- verdict_table(computation_result(case$edit))
    expect_identical(row$value, case$value, info = name)
    expect_identical(row$pass, case$pass %||% TRUE, info = name)
    expect_match(row$note, case$note, fixed = TRUE, info = name)
  }
  row <- verdict_table(computation_result())
  expect_identical(
    row$criterion,
    paste(
      "at least 0.95 of the recovery fits at 100 trials and above have a",
      "largest Rhat of at most 1.05 and at most 10 divergent transitions; the",
      "effective sample size is reported, not judged"
    )
  )
})

test_that("computation reads its bars from the plan's convergence", {
  two_at <- function(cells) {
    cells$max_rhat[at_reference(cells, 2L)] <- 1.03
    cells
  }
  default <- verdict_table(computation_result(two_at))
  expect_identical(default$value, 1)
  strict <- verdict_table(
    computation_result(two_at, convergence = list(rhat_max = 1.01))
  )
  expect_identical(strict$value, 38 / 40)
  expect_match(strict$criterion, "largest Rhat of at most 1.01", fixed = TRUE)
})

# A mock run over 4, 4 and 16 subjects at 10, 20 and 40 trials, two
# replications each and judged as such; the reference design is 20 trials
reference_run <- function(dir, ...) {
  plan <- small_validation_plan(
    grid = data.frame(n_subjects = c(4L, 4L, 16L), n_trials = c(10L, 20L, 40L)),
    criteria = list(reps_min = 2), ...
  )
  mock_validation(plan, dir, validation_mock_fitter())
}

recovery_rows <- function(result) {
  verdicts <- verdict_table(result)
  verdicts[verdicts$stage == "recovery", ]
}

test_that("recovery judges five rows, in order", {
  skip_validation_run()
  result <- reference_run(withr::local_tempdir())
  rows <- recovery_rows(result)
  expect_identical(nrow(rows), 5L)
  criteria <- rows$criterion
  expect_match(criteria[[1L]], "^95% interval coverage of every population")
  expect_match(criteria[[2L]], "^95% interval coverage of every between-subj")
  expect_match(criteria[[2L]], "divided by the number of SDs$")
  expect_match(criteria[[3L]], "within \\+/-0\\.5 .* at 20 trials and above$")
  expect_match(criteria[[4L]], "^subject-level 95% interval coverage of at")
  expect_match(criteria[[4L]], "at least 0.9 ", fixed = TRUE)
  expect_identical(rows$criterion[[5L]], "at least 2 replications per design")
  expect_identical(rows$value[[5L]], 2)
  expect_identical(result$reference_trials, 20L)
})

test_that("a plan without varying parameters has no SD or subject row", {
  skip_validation_run()
  # SBC passes: neither the record nor the per-fit diagnostics flag a fit
  passing_sbc <- function(result) {
    meta <- attr(result$sbc, "bmmtools_sbc")
    meta$diagnostics[c("n_high_rhat", "n_low_ess_to_rank", "n_missing")] <- 0L
    attr(result$sbc, "bmmtools_sbc") <- meta
    fits <- result$sbc$default_diagnostics
    fits$max_rhat <- rep(1, nrow(fits))
    fits$min_ess_to_rank <- rep(1, nrow(fits))
    result$sbc$default_diagnostics <- fits
    result$verdicts <- verdict_table(result)
    result
  }
  flat <- passing_sbc(mock_validation(
    small_validation_plan(
      sds = c(thetat = 0, kappa = 0),
      criteria = list(reps_min = 2, sbc_flagged_fits_max = 0)
    ),
    withr::local_tempdir(), validation_mock_fitter()
  ))
  rows <- recovery_rows(flat)
  expect_identical(nrow(rows), 3L)
  expect_match(rows$criterion[[1L]], "every population parameter, pooled")
  expect_match(rows$criterion[[2L]], "^mean z-score within")
  expect_match(rows$criterion[[3L]], "replications per design$")
  expect_identical(validation_headline(flat)$state, "validated")

  # with subject-varying parameters, SD rows missing from the result leave
  # the SD row not judged
  varying <- passing_sbc(mock_validation(
    small_validation_plan(criteria = list(reps_min = 2)),
    withr::local_tempdir(), validation_mock_fitter()
  ))
  expect_identical(validation_headline(varying)$state, "validated")
  sd <- varying$recovery$level == "sd"
  expect_true(any(sd))
  varying$recovery$level[sd] <- "not an SD"
  rows <- recovery_rows(varying)
  expect_identical(nrow(rows), 5L)
  expect_true(is.na(rows$pass[[2L]]))
  expect_identical(rows$note[[2L]], "not judged: no SD rows were scored")
  varying$verdicts <- verdict_table(varying)
  expect_identical(validation_headline(varying)$state, "not judged")
})

test_that("the bias row is the mean z over the fits from the reference up", {
  skip_validation_run()
  result <- reference_run(withr::local_tempdir())
  with_z <- function(kappa) {
    rec <- result$recovery
    population <- rec$level == "population"
    rec$z[population] <- 0
    for (condition in names(kappa)) {
      at <- which(population & rec$term == "kappa" & rec$condition == condition)
      rec$z[at[order(rec$replication[at])]] <- kappa[[condition]]
    }
    out <- result
    out$recovery <- rec
    out
  }
  # 10 trials (row-1) is below the reference and is left out at any z; the
  # mean of 0.5, 0.6, 0.4 and 0.54 is 0.51
  far <- with_z(list(
    "row-1" = c(3, 3), "row-2" = c(0.5, 0.6), "row-3" = c(0.4, 0.54)
  ))
  row <- recovery_rows(far)[3L, ]
  expect_equal(row$value, 0.51)
  expect_false(row$pass)
  expect_identical(row$note, "kappa: mean z 0.51")
  # the mean of 0.5, 0.6, 0.4 and 0.46 is 0.49
  near <- with_z(list(
    "row-1" = c(3, 3), "row-2" = c(0.5, 0.6), "row-3" = c(0.4, 0.46)
  ))
  row <- recovery_rows(near)[3L, ]
  expect_equal(row$value, 0.49)
  expect_true(row$pass)
  # from 40 trials, row-3 alone: (0.4 + 0.54) / 2 = 0.47
  far$plan$reference_trials <- 40L
  row <- recovery_rows(far)[3L, ]
  expect_equal(row$value, 0.47)
  expect_true(row$pass)
  expect_match(row$criterion, "at 40 trials and above$")
  # the number the row judges is in the numbers, under its own condition
  numbers <- card_numbers(far)
  z <- numbers[
    numbers$stage == "recovery" & numbers$metric == "z_mean" &
      numbers$condition == "from 40 trials" &
      numbers$level == "population" & numbers$term == "kappa",
  ]
  expect_equal(z$value, 0.47)
  # the SD of 0.4 and 0.54 over the root of 2
  expect_equal(z$mcse, stats::sd(c(0.4, 0.54)) / sqrt(2))
})

test_that("the bias row judges the parameters that have a mean z-score", {
  skip_validation_run()
  result <- reference_run(withr::local_tempdir())
  # kappa has no z-score at 20 trials and above; thetat's are `thetat_z`.
  # As in the identifiability verdict, the row judges the finite means and
  # is not judged only when there is none
  without_kappa <- function(thetat_z) {
    rec <- result$recovery
    population <- rec$level == "population"
    rec$z[population] <- thetat_z
    rec$z[population & rec$term == "kappa" & rec$condition != "row-1"] <- NA
    out <- result
    out$recovery <- rec
    out
  }
  cases <- list(
    list(thetat_z = 0.2, value = 0.2, pass = TRUE, note = NA_character_),
    list(
      thetat_z = 0.8, value = 0.8, pass = FALSE, note = "thetat: mean z 0.8"
    ),
    list(
      thetat_z = NA, value = NA_real_, pass = NA,
      note = "not judged: no z-scores"
    )
  )
  for (case in cases) {
    row <- recovery_rows(without_kappa(case$thetat_z))[3L, ]
    label <- paste("thetat z", case$thetat_z)
    expect_equal(row$value, case$value, info = label)
    expect_identical(row$pass, case$pass, info = label)
    expect_identical(row$note, case$note, info = label)
  }
})

test_that("subject coverage is the mean of each fit's share", {
  skip_validation_run()
  result <- reference_run(withr::local_tempdir())
  rec <- result$recovery
  # one of the 4 subjects of each fit at 10 and 20 trials misses kappa: 4
  # fits at 0.75 and 2 fits of 16 subjects at 1 give (4 * 0.75 + 2) / 6 =
  # 0.833, below 0.9, where the 48 intervals pooled give 44 / 48 = 0.917
  subject <- rec$level == "subject" & rec$term == "kappa"
  for (condition in c("row-1", "row-2")) {
    for (replication in 1:2) {
      fit <- rec$condition == condition & rec$replication == replication
      at <- which(subject & fit)
      first <- at[order(rec$id[at])][[1L]]
      rec$ci_low[first] <- rec$true_value[first] + 1
      rec$ci_high[first] <- rec$true_value[first] + 2
    }
  }
  missed <- result
  missed$recovery <- rec
  row <- recovery_rows(missed)[4L, ]
  expect_equal(row$value, 5 / 6)
  expect_false(row$pass)
  expect_identical(row$note, "kappa: 0.833")
  numbers <- card_numbers(missed)
  coverage <- numbers[
    numbers$stage == "recovery" & numbers$condition == "all" &
      numbers$level == "subject" & numbers$metric == "coverage",
  ]
  expect_equal(
    coverage$value[coverage$term == "kappa"], 5 / 6
  )
  shares <- c(0.75, 0.75, 0.75, 0.75, 1, 1)
  expect_equal(
    coverage$mcse[coverage$term == "kappa"], stats::sd(shares) / sqrt(6)
  )
  expect_equal(coverage$value[coverage$term == "thetat"], 1)
})

test_that("the SDs are held to the pooled coverage test", {
  skip_validation_run()
  result <- reference_run(withr::local_tempdir())
  miss_sd <- function(n) {
    rec <- result$recovery
    at <- which(rec$level == "sd" & rec$term == "kappa")
    at <- at[order(rec$condition[at], rec$replication[at])][seq_len(n)]
    rec$ci_low[at] <- rec$true_value[at] + 1
    rec$ci_high[at] <- rec$true_value[at] + 2
    out <- result
    out$recovery <- rec
    out
  }
  # 6 kappa SD intervals; two SDs, so the bar is 0.05 / 2: 4 of 6 covered
  # has pbinom(4, 6, 0.95) = 0.0328 and passes, 3 of 6 has 0.00223 and
  # fails
  row <- recovery_rows(miss_sd(2L))[2L, ]
  expect_equal(row$value, 4 / 6)
  expect_true(row$pass)
  row <- recovery_rows(miss_sd(3L))[2L, ]
  expect_equal(row$value, 3 / 6)
  expect_false(row$pass)
  expect_identical(row$note, "kappa: 3 of 6 covered, p = 0.00223")
  # the pooled test itself, at 60 intervals of one of three SDs: 52
  # covered fails and 54 passes against 0.05 / 3
  for (case in list(list(k = 52, pass = FALSE), list(k = 54, pass = TRUE))) {
    rows <- tibble::tibble(
      term = c("a", "b", "c"), condition = "all",
      coverage = c(case$k / 60, 1, 1), n_replications = 60L
    )
    verdict <- coverage_verdict(
      "SDs", rows, "condition", default_validation_criteria(), "none"
    )
    expect_identical(verdict$pass, case$pass, info = case$k)
    expect_identical(
      stats::pbinom(case$k, 60, 0.95) < 0.05 / 3, !case$pass,
      info = case$k
    )
  }
})

test_that("fewer replications than reps_min leave recovery not judged", {
  skip_validation_run()
  # a plan of two replications, with the calibration's per-fit checks
  # passed by hand so that nothing else withholds the headline
  passing <- function(result) {
    meta <- attr(result$sbc, "bmmtools_sbc")
    meta$diagnostics[c("n_high_rhat", "n_low_ess_to_rank", "n_missing")] <- 0L
    attr(result$sbc, "bmmtools_sbc") <- meta
    result
  }
  dir <- withr::local_tempdir()
  short <- passing(mock_validation(
    small_validation_plan(criteria = list(sbc_flagged_fits_max = 0)),
    dir, validation_mock_fitter()
  ))
  row <- recovery_rows(short)[5L, ]
  expect_identical(row$value, 2)
  expect_true(is.na(row$pass))
  expect_identical(row$note, "not judged: fewer than 10 replications")
  headline <- validation_headline(short)
  expect_identical(headline$state, "not judged")
  expect_identical(headline$stages, "recovery")
  judged <- passing(mock_validation(
    small_validation_plan(
      criteria = list(sbc_flagged_fits_max = 0, reps_min = 2)
    ),
    dir, validation_mock_fitter()
  ))
  expect_true(recovery_rows(judged)$pass[[5L]])
  expect_identical(validation_headline(judged)$state, "validated")
})

test_that("a new bias bar or reference design fits nothing and rejudges", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  fitter <- validation_mock_fitter()
  first <- mock_validation(small_validation_plan(), dir, fitter)
  expect_true(recovery_rows(first)$pass[[3L]])
  numbers <- first$numbers
  numbers <- numbers[
    numbers$stage == "computation" &
      numbers$condition %in% "from 20 trials",
  ]
  expect_identical(
    numbers$metric,
    c(
      "n_failed_rhat_divergent", "n_low_ess_only", "n_cells",
      "rate_rhat_divergent"
    )
  )
  # 6 x 20, two cells, both pass
  expect_identical(numbers$value, c(0, 0, 2, 1))

  mock <- validation_mock_fitter()
  stricter <- mock_validation(
    small_validation_plan(criteria = list(bias_z_max = 0.1)), dir, mock
  )
  expect_identical(mock$calls$n, 0L)
  ran <- stricter$stages$status == "ok" & stricter$stages$stage != "run_record"
  expect_true(all(stricter$stages$resumed[ran]))
  # the mock's kappa z is (0 - log(8)) / 5, beyond 0.1
  row <- recovery_rows(stricter)[3L, ]
  expect_false(row$pass)
  expect_equal(row$value, log(8) / 5)

  mock <- validation_mock_fitter()
  lower <- mock_validation(
    small_validation_plan(reference_trials = 10), dir, mock
  )
  expect_identical(mock$calls$n, 0L)
  expect_identical(lower$reference_trials, 10L)
  row <- lower$verdicts[lower$verdicts$stage == "computation", ]
  expect_identical(row$note, "4 of 4 fits at 10 trials and above pass")
})
