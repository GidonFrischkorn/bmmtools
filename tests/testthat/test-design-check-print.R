# The report and the plot of design_check(). Rates are set by hand on a
# mock run: the mock returns 0 for every estimate, so the intervals of the
# effect rows are rewritten to exclude 0 in a chosen number of
# replications.

dcp_run <- function(reps, ...) {
  args <- list(
    model = bmm::mixture2p(resp_error = "y"),
    pars = list(kappa = c(A = 8, B = 5), thetat = 0.75),
    n_subjects = 6, n_trials = 20,
    sds = c(kappa = 0.3, thetat = 0.5),
    effect_sds = c(kappa = 0.15, thetat = 0.2),
    dir = withr::local_tempdir(.local_envir = parent.frame()),
    reps = reps, seed = 3, .fitter = grid_mock_fitter()$fitter
  )
  given <- list(...)
  args[names(given)] <- given
  suppressMessages(do.call(design_check, args))
}

# the effect of `term` excludes 0 in the first `hits` replications, with an
# estimate of the true effect's sign there and of the other sign elsewhere
set_detected <- function(x, term, hits) {
  rows <- x$level == "effect" & x$term == term
  truth <- x$true_value[rows]
  hit <- x$replication[rows] <= hits
  sign <- ifelse(truth == 0, 1, sign(truth))
  x$estimate[rows] <- ifelse(hit, sign * 0.5, -sign * 0.1)
  x$ci_low[rows] <- ifelse(hit, sign * 0.5 - 0.2, -0.3)
  x$ci_high[rows] <- ifelse(hit, sign * 0.5 + 0.2, 0.3)
  lo <- pmin(x$ci_low[rows], x$ci_high[rows])
  hi <- pmax(x$ci_low[rows], x$ci_high[rows])
  x$ci_low[rows] <- lo
  x$ci_high[rows] <- hi
  x$covered[rows] <- lo <= truth & truth <= hi
  x
}

# the Wilson score interval written out from its definition, rounded as
# the report rounds it
wilson_text <- function(hits, n) {
  z <- stats::qnorm(0.975)
  p <- hits / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  spread <- z / (1 + z^2 / n) * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  sprintf(
    "%.2f [%.2f, %.2f]", p, max(0, centre - spread), min(1, centre + spread)
  )
}

test_that("the report gives each rate with its Wilson interval", {
  skip_if_no_bmm_model("mixture2p")
  x <- set_detected(dcp_run(20), "kappa_condition1", 16)
  x <- set_detected(x, "thetat_condition1", 1)
  lines <- format(x)

  expect_identical(wilson_text(16, 20), "0.80 [0.58, 0.92]")
  expect_true(any(grepl(
    paste("detected", wilson_text(16, 20)), lines,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    paste("false-positive rate", wilson_text(1, 20)), lines,
    fixed = TRUE
  )))
  # every rate is followed by its interval
  rated <- grep("^ +.*(detected |false-positive rate |coverage |recovered )",
    lines,
    value = TRUE
  )
  expect_gt(length(rated), 0L)
  for (line in rated) {
    expect_match(
      line, "(detected|rate|coverage|recovered) [0-9.]+ \\[[0-9.]+, [0-9.]+\\]",
      label = line
    )
  }
  # natural and link values, the effect in words
  expect_true(any(grepl("kappa in A: 8.000 -> log 2.079", lines, fixed = TRUE)))
  expect_true(any(grepl("kappa in B: 5.000 -> log 1.609", lines, fixed = TRUE)))
  expect_true(any(grepl(
    "kappa: B - A, 8.000 -> 5.000, log scale -0.470", lines,
    fixed = TRUE
  )))
  # a true effect of 0 is reported apart, as a false-positive rate
  null_start <- grep("^No true effect", lines)
  expect_length(null_start, 1L)
  expect_true(any(grepl("^  thetat: B - A", lines[-seq_len(null_start)])))
  effects_start <- grep("^Effects", lines)
  expect_lt(effects_start, null_start)
  # population lines carry no detection rate
  population <- lines[seq(grep("^Parameters", lines), length(lines))]
  expect_false(any(grepl("detected|false-positive", population)))
  expect_false(any(grepl("-0.00", lines, fixed = TRUE)))
  verdict <- grep("smallest_design(", lines, fixed = TRUE, value = TRUE)
  expect_length(verdict, 1L)
  expect_match(
    verdict, 'x$term %in% c("kappa_condition1"), ]',
    fixed = TRUE
  )
})

# the R code in backticks of the report's verdict line
verdict_code <- function(lines) {
  verdict <- grep("smallest_design(", lines, fixed = TRUE, value = TRUE)
  expect_length(verdict, 1L)
  code <- regmatches(verdict, gregexpr("`[^`]+`", verdict))[[1L]]
  gsub("`", "", code[!grepl("^`(summary|plot)\\(", code)])
}

test_that("the suggested verdict reads the converged effect rows only", {
  skip_if_no_bmm_model("mixture2p")
  x <- dcp_run(2, n_subjects = c(6, 8))
  # one fit did not converge
  x$converged[x$condition == "row-2" & x$replication == 1L] <- FALSE
  code <- verdict_code(format(x))
  expect_no_match(code, "thetat_condition1", fixed = TRUE)
  # the subset the line names: effect rows of true effects, from converged
  # fits; the effect term's sd and subject rows are not in it
  env <- new.env()
  env$x <- x
  eval(parse(text = code[[1L]]), envir = env)
  subset <- env$effects
  expect_gt(nrow(subset), 0L)
  expect_setequal(unique(subset$term), "kappa_condition1")
  expect_setequal(unique(subset$level), "effect")
  expect_true(any(x$term == "kappa_condition1" & x$level != "effect"))
  expect_true(all(subset$converged))
  expect_true(all(subset$true_value != 0))
  expect_false(any(
    subset$condition == "row-2" & subset$replication == 1L
  ))
  # and the call it suggests runs on it
  target <- "target = c(detected = 0.5), along = \"n_subjects\", by = NULL)"
  call <- sub("target = )", target, code[[2L]], fixed = TRUE)
  expect_s3_class(eval(parse(text = call), envir = env), "data.frame")

  none <- dcp_run(2, pars = c(kappa = 8, thetat = 0.75), effect_sds = NULL)
  none$converged[none$replication == 1L] <- FALSE
  code <- verdict_code(format(none))
  env$x <- none
  subset <- eval(parse(text = sub(
    "^smallest_design\\((.*), target = \\)$", "\\1", code
  )), envir = env)
  expect_gt(nrow(subset), 0L)
  expect_true(all(subset$converged))
})

test_that("with no true effect the suggested subset has no effect rows", {
  skip_if_no_bmm_model("mixture2p")
  x <- dcp_run(
    2,
    pars = list(kappa = c(A = 8, B = 8), thetat = c(A = 0.75, B = 0.75))
  )
  # one fit did not converge
  x$converged[x$condition == "row-1" & x$replication == 1L] <- FALSE
  lines <- format(x)
  code <- verdict_code(lines)
  expect_length(code, 1L)
  env <- new.env()
  env$x <- x
  subset <- eval(parse(text = sub(
    "^smallest_design\\((.*), target = \\)$", "\\1", code
  )), envir = env)
  expect_gt(nrow(subset), 0L)
  # the terms without an effect leave; sd and subject rows stay
  expect_false(any(subset$level == "effect"))
  expect_true(any(x$level == "effect"))
  expect_true(all(subset$converged))
  expect_false(any(subset$condition == "row-1" & subset$replication == 1L))
  expect_true(any(x$condition == "row-1" & x$replication == 1L))
  # summary() and plot() read every fit, and the line says so
  note <- grep("summary(x)", lines, fixed = TRUE, value = TRUE)
  expect_length(note, 1L)
  expect_match(note, "converged or not", fixed = TRUE)
})

test_that("rates use converged fits only and keep designs without one", {
  skip_if_no_bmm_model("mixture2p")
  # one design's fits did not converge
  x <- set_detected(dcp_run(2, n_subjects = c(6, 8)), "kappa_condition1", 2)
  x$converged[x$condition == "row-2"] <- FALSE
  cells <- attr(x, "cells")
  cells$converged[cells$condition == "row-2"] <- FALSE
  attr(x, "cells") <- cells
  lines <- format(x)
  eight <- grep("8 subjects x 20 trials", lines, value = TRUE)
  six <- grep("6 subjects x 20 trials", lines, value = TRUE)
  expect_gt(length(eight), 0L)
  expect_true(all(grepl("no converged fit", eight, fixed = TRUE)))
  expect_false(any(grepl("no converged fit", six, fixed = TRUE)))
  expect_true(any(grepl(
    paste("detected", wilson_text(2, 2)), six,
    fixed = TRUE
  )))
  expect_true(any(grepl("fits converged: 2 of 4", lines, fixed = TRUE)))

  # every fit of one design failed: the design is still reported
  failing <- grid_mock_fitter(fail_on = function(n, data, dots) {
    n > 1 && nlevels(data$id) == 8
  })
  y <- suppressWarnings(
    dcp_run(2, n_subjects = c(6, 8), .fitter = failing$fitter)
  )
  lines <- format(y)
  eight <- grep("8 subjects x 20 trials", lines, value = TRUE)
  expect_gt(length(eight), 0L)
  expect_true(all(grepl("no converged fit", eight, fixed = TRUE)))
})

test_that("a design check from a newer bmmtools prints as a recovery object", {
  skip_if_no_bmm_model("mixture2p")
  x <- dcp_run(1)
  echo <- attr(x, "design_check")
  echo$version <- 2L
  attr(x, "design_check") <- echo
  lines <- format(x)
  expect_match(lines[[1L]], "newer bmmtools", fixed = TRUE)
  plain <- utils::capture.output(print(structure(
    x,
    class = setdiff(class(x), "bmmtools_design_check")
  )))
  expect_identical(lines[-1L], plain)
})

test_that("under bmm's defaults the report names the prior of each effect", {
  skip_if_no_bmm_model("mixture2p")
  x <- dcp_run(1)
  echo <- attr(x, "design_check")
  echo$effect_priors <- c(kappa = "normal(0, 1)", thetat = "normal(0, 2.5)")
  attr(x, "design_check") <- echo
  expect_true(any(grepl(
    paste(
      "Priors: bmm's defaults; on the condition effects kappa normal(0, 1),",
      "thetat normal(0, 2.5)"
    ),
    format(x),
    fixed = TRUE
  )))
  echo$effect_priors <- NULL
  attr(x, "design_check") <- echo
  expect_true("Priors: bmm's defaults" %in% format(x))
})

test_that("rates of 0 and 1 keep their interval inside [0, 1]", {
  skip_if_no_bmm_model("mixture2p")
  x <- set_detected(dcp_run(10), "kappa_condition1", 0)
  x <- set_detected(x, "thetat_condition1", 10)
  lines <- format(x)
  expect_identical(wilson_text(0, 10), "0.00 [0.00, 0.28]")
  expect_identical(wilson_text(10, 10), "1.00 [0.72, 1.00]")
  expect_true(any(grepl(
    paste("detected", wilson_text(0, 10)), lines,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    paste("false-positive rate", wilson_text(10, 10)), lines,
    fixed = TRUE
  )))
  expect_false(any(grepl("-0.00", lines, fixed = TRUE)))
})

test_that("without conditions the report has no effect sections", {
  skip_if_no_bmm_model("mixture2p")
  x <- dcp_run(2, pars = c(kappa = 8, thetat = 0.75), effect_sds = NULL)
  lines <- format(x)
  expect_false(any(grepl("^Effects|^No true effect", lines)))
  expect_true(any(grepl("^Individual differences", lines)))
  # the model's most specific class, which differs between bmm builds
  cls <- utils::tail(class(bmm::mixture2p(resp_error = "y")), 1L)
  expect_output(
    print(x), paste0("Design check of a <", cls, "> model"),
    fixed = TRUE
  )
})

test_that("a softmax weight that moves only on the link scale is explained", {
  skip_if_no_bmm_model("mixture3p")
  x <- dcp_run(
    1,
    model = bmm::mixture3p(
      resp_error = "y", nt_features = paste0("nt", 1:2), set_size = 3
    ),
    pars = list(kappa = 8, thetat = c(A = 0.6, B = 0.5), thetant = 0.2),
    sds = c(kappa = 0.3, thetat = 0.2, thetant = 0.2),
    effect_sds = c(kappa = 0.1, thetat = 0.1, thetant = 0.1),
    trial_design = data.frame(nt1 = rep(2, 20), nt2 = rep(-2, 20))
  )
  lines <- format(x)
  expect_true(any(grepl(
    paste(
      "thetant is the same in both conditions on the natural scale; its",
      "softmax link value changes because thetat does."
    ),
    lines,
    fixed = TRUE
  )))
})

test_that("plot() is plot_design() with defaults read from the design", {
  skip_if_no_bmm_model("mixture2p")
  skip_if_not_installed("ggplot2")
  cases <- list(
    conditions = list(
      x = dcp_run(2, n_subjects = c(6, 8, 10), n_trials = c(20, 30)),
      expected = list(
        type = "profile", level = "effect", metric = "detected",
        x_axis = "n_subjects", color_by = "n_trials"
      )
    ),
    individual = list(
      x = dcp_run(
        2,
        pars = c(kappa = 8, thetat = 0.75), effect_sds = NULL,
        n_subjects = c(6, 8), n_trials = c(20, 30)
      ),
      expected = list(
        level = "subject", metric = "r",
        x_axis = "n_trials", color_by = "n_subjects"
      )
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    drawn <- suppressWarnings(ggplot2::layer_data(plot(case$x)))
    direct <- suppressWarnings(ggplot2::layer_data(
      do.call(plot_design, c(list(case$x), case$expected))
    ))
    expect_identical(drawn, direct, label = name)
  }
  x <- cases$conditions$x
  expect_identical(
    suppressWarnings(ggplot2::layer_data(plot(x, metric = "sign_recovery"))),
    suppressWarnings(ggplot2::layer_data(plot_design(
      x,
      type = "profile", level = "effect", metric = "sign_recovery",
      x_axis = "n_subjects", color_by = "n_trials"
    )))
  )
})
