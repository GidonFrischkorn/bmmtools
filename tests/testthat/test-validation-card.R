# Rendering needs the quarto package and the Quarto CLI; every test that renders
# skips without them, and the tests that do not render run on every runner.

skip_card_render <- function() {
  skip_validation_run()
  skip_on_cran()
  skip_if_not_installed("quarto")
  skip_if(is.null(quarto::quarto_path()), "the Quarto CLI is not installed")
}

# A result with an earlier run to compare with and one model section
card_result <- function(dir) {
  plan <- small_validation_plan()
  plan$sections <- list(
    list(title = "Mixture weights", numbers = "computation")
  )
  mock_validation(plan, dir, validation_mock_fitter())
  later <- mock_validation(plan, dir, validation_mock_fitter(),
    previous = file.path(dir, "result.rds")
  )
  # one moved row, so the changes section has a table
  later$changes$moved[[1L]] <- TRUE
  later <- card_fix_timings(later)
  saveRDS(later, file.path(dir, "result.rds"))
  later
}

# Sets every clock-dependent number the typed-number check reads to a
# constant (whole seconds, 0.25 s per fit), so no timing rounds to a number
# a test types.
card_fix_timings <- function(result) {
  stages <- result$stages
  timed <- !is.na(stages$seconds)
  stages$seconds[timed] <- 2 * stages$order[timed]
  stages$started[timed] <- card_clock + stages$order[timed]
  stages$finished[timed] <- stages$started[timed] + stages$seconds[timed]
  result$stages <- stages

  # the run record's stage time is the end row's time, as in a real run
  fix_record <- function(info, seconds) {
    info$timestamp <- card_clock
    info$cores <- 8L
    info$memory_gb <- 16
    info$seconds <- seconds
    info
  }
  result$run_info <- fix_record(result$run_info, c(0, 2))
  result$run_record <- fix_record(result$run_record, 2)

  # the numbers table repeats the stage times and the median fit time
  fixed_value <- function(rows) {
    value <- rep(NA_real_, nrow(rows))
    is_seconds <- rows$metric == "seconds"
    at <- match(rows$stage[is_seconds], stages$stage)
    value[is_seconds] <- 2 * stages$order[at]
    value[rows$metric == "median_fit_seconds"] <- 0.25
    value
  }
  value <- fixed_value(result$numbers)
  timing <- !is.na(value)
  result$numbers$value[timing] <- value[timing]
  result$computation$median_fit_seconds[] <- 0.25

  # the changes table compares the same metrics with an earlier run; the
  # row marked as moved is the one whose old value differs
  changes <- result$changes
  new <- fixed_value(changes)
  timing <- !is.na(new)
  changes$new[timing] <- new[timing]
  changes$old[timing] <- new[timing]
  moved <- which(changes$moved %in% TRUE & timing)[[1L]]
  changes$old[moved] <- new[moved] + 3
  changes$diff[timing] <- changes$new[timing] - changes$old[timing]
  result$changes <- changes
  result
}

card_clock <- as.POSIXct("2026-01-01 12:00:00", tz = "UTC")

test_that("the card fixture fixes its timings", {
  skip_validation_run()
  first <- card_result(withr::local_tempdir())
  second <- card_result(withr::local_tempdir())

  # a page printing a dense grid of candidate numbers: the numbers the
  # typed-number check leaves unexplained must not depend on the build
  page <- withr::local_tempfile(fileext = ".html")
  grid <- c(
    format(seq(0.001, 0.999, by = 0.001)), "1", "2", "4", "6", "8", "10",
    "12", "14", "16", "20", "0.731"
  )
  writeLines(paste0("<p>", paste(grid, collapse = " "), "</p>"), page)
  expect_identical(
    card_unexplained_numbers(page, first),
    card_unexplained_numbers(page, second)
  )

  typed <- withr::local_tempfile(fileext = ".html")
  writeLines("<p>Coverage was 0.731 in the pilot.</p>", typed)
  expect_identical(card_unexplained_numbers(typed, first), "0.731")
})

# A number as the card prints it: three significant digits
card_printed <- function(x) format(signif(x, 3), trim = TRUE)

# rendering once per file: each render costs seconds
rendered <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      dir <- tempfile("bmmtools-card-")
      dir.create(dir)
      result <- card_result(dir)
      out <- file.path(dir, "card.html")
      value <- render_card(result, out)
      cache <<- list(
        dir = dir, result = result, out = out, value = value,
        html = paste(readLines(out, warn = FALSE), collapse = "\n"),
        text = card_visible_text(out)
      )
    }
    cache
  }
})

# The rendered card's result changed by `change`, rendered again
rerender <- function(change, envir = parent.frame()) {
  result <- change(rendered()$result)
  out <- file.path(withr::local_tempdir(.local_envir = envir), "card.html")
  render_card(result, out)
  list(result = result, out = out, text = card_visible_text(out))
}

# arguments

test_that("render_card checks its arguments before it renders", {
  expect_error(render_card(NULL, tempfile()), "not `NULL`")
  expect_error(render_card(1, tempfile()), "validation result")
  expect_error(
    render_card(file.path(tempdir(), "no-such-result.rds"), tempfile()),
    "does not exist"
  )
  dir <- withr::local_tempdir()
  saveRDS(list(a = 1), file.path(dir, "other.rds"))
  expect_error(
    render_card(file.path(dir, "other.rds"), tempfile()), "validation result"
  )
  result <- structure(list(), class = "bmmtools_validation")
  expect_error(render_card(result, c("a", "b")), "single file path")
  expect_error(render_card(result, tempfile(), format = "pdf"), "html")
  expect_error(
    render_card(result, tempfile(), template = file.path(dir, "none.qmd")),
    "template"
  )
})

test_that("render_card names quarto and its CLI when either is missing", {
  result <- structure(list(), class = "bmmtools_validation")
  local_mocked_bindings(quarto_cli_path = function() NULL)
  skip_if_not_installed("quarto")
  expect_error(render_card(result, tempfile()), "Quarto CLI")
})

# the template

test_that("the template's prose carries no literal number", {
  template <- system.file("card", "card.qmd", package = "bmmtools")
  expect_true(nzchar(template))
  prose <- card_template_prose(template)
  expect_true(length(prose) > 0L)
  expect_identical(grep("[0-9]", prose, value = TRUE), character())
})

test_that("card_template_prose drops chunks and inline code only", {
  file <- withr::local_tempfile(fileext = ".qmd")
  writeLines(c(
    "---", "title: card", "---", "Coverage `r x[1]` of 3.", "```{r}",
    "y <- 2", "```", "Done."
  ), file)
  prose <- card_template_prose(file)
  expect_identical(prose, c("title: card", "Coverage  of 3.", "Done."))
})

# The small plan run against the mock under this calibration prior, and its card
render_prior_card <- function(sbc, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  design <- list(
    n_subjects = 4L, n_trials = 4L, n_sims = 5L, thin_ranks = 1,
    cores_per_fit = 1
  )
  plan <- small_validation_plan(sbc = c(design, sbc))
  result <- mock_validation(plan, dir, validation_mock_fitter())
  out <- file.path(dir, "card.html")
  render_card(result, out)
  list(result = result, out = out, text = card_visible_text(out))
}

# rendered

test_that("render_card writes one self-contained HTML file", {
  skip_card_render()
  card <- rendered()
  expect_identical(card$value, card$out)
  expect_true(file.exists(card$out))
  # embed-resources: no folder of assets beside the card
  expect_false(dir.exists(file.path(card$dir, "card_files")))
  # nothing is left beside the installed template
  shipped <- dirname(system.file("card", "card.qmd", package = "bmmtools"))
  expect_false(file.exists(file.path(shipped, "card.html")))
})

test_that("the top of the card gives state, reason and three facts", {
  skip_card_render()
  # four designs of two data sets each; the read-off is 20 trials
  plan <- readoff_validation_plan()
  dir <- withr::local_tempdir()
  base <- mock_validation(plan, dir, validation_mock_fitter())
  base$run_headline <- NULL
  base$run_info$model_version <- "simple"
  attr(base$plan$model, "call") <- quote(sdm("y", activation = "laplace"))
  gating <- base$verdicts$gates & base$verdicts$status == "ok"
  headline <- function(state, stages = character()) {
    list(state = state, stages = stages, text = "the stored headline")
  }
  passed <- base
  passed$verdicts$pass[gating] <- TRUE
  passed$headline <- headline("validated")

  missed <- passed
  at <- which(missed$verdicts$stage == "recovery")[[1L]]
  missed$verdicts[at, c("value", "pass", "shown")] <- list(0.6, FALSE, "60%")
  # the read-off's bar was not reached, and its row says so
  at <- which(missed$verdicts$stage == "data_requirements")[[1L]]
  missed$verdicts[at, c("value", "pass", "shown")] <- list(
    NA, FALSE, "not reached"
  )
  missed$headline <- headline("not validated", "recovery")

  open <- passed
  at <- which(open$verdicts$stage == "computation")[[1L]]
  open$verdicts$pass[[at]] <- NA
  open$verdicts$note[[at]] <- "not judged: no fit"
  at <- which(open$verdicts$stage == "data_requirements")[[1L]]
  open$verdicts[at, c("value", "pass", "shown")] <- list(NA, NA, NA)
  open$headline <- headline("not judged", "computation")

  stopped <- c(
    "recovery", "computation", "identifiability", "individual_differences",
    "data_requirements", "posterior_checks"
  )
  incomplete <- passed
  incomplete[stopped] <- NULL
  at <- incomplete$stages$stage %in% stopped
  incomplete$stages$status[at] <- "skipped"
  incomplete$stages$status[incomplete$stages$stage == "recovery"] <- "failed"
  incomplete$stages$message[at] <- "cell 3 stopped"
  incomplete$numbers <- card_numbers(incomplete)
  incomplete$guidance <- card_guidance(incomplete)
  incomplete$verdicts <- verdict_table(incomplete)
  incomplete$headline <- headline("incomplete", stopped[-6L])

  simulated <- "8 5 or 8 subjects, 10, 20 or 40 trials"
  cases <- list(
    validated = list(
      passed, "Validated",
      "All 4 checks that count for the verdict were passed.",
      "20 for r \u2265 0.8 (lower limit), 8 subjects", simulated
    ),
    "not validated" = list(
      missed, "Not validated",
      paste(
        "1 of 4 checks that count for the verdict was not passed: Parameter",
        "recovery (intervals that contain the true value: population means,",
        "60%, needed: not reliably below 95%). The other 3 were passed."
      ),
      "not reached for r \u2265 0.8 (lower limit), 8 subjects", simulated
    ),
    "not judged" = list(
      open, "Not judged",
      paste(
        "1 of 4 checks that count for the verdict could not be judged:",
        "Computation (no fit). The other 3 were passed."
      ),
      "not judged for r \u2265 0.8 (lower limit), 8 subjects", simulated
    ),
    incomplete = list(
      incomplete, "Incomplete",
      paste(
        "No verdict yet: 5 required checks have no result for this plan.",
        "Failed: Parameter recovery. Skipped: Computation, Identifiability,",
        "Individual differences and Data requirements."
      ),
      "\u2013 the check has no result for this plan (skipped)",
      "\u2013 the recovery has no result for this plan (failed)"
    )
  )
  info <- base$run_info[base$run_info$when == "start", ]
  for (case in names(cases)) {
    shown <- cases[[case]]
    out <- file.path(dir, "card.html")
    render_card(shown[[1L]], out)
    day <- format(
      max(shown[[1L]]$stages$finished[-1L], na.rm = TRUE), "%Y-%m-%d",
      tz = "UTC"
    )
    expect_identical(
      card_part(out, shown[[2L]])$text,
      paste(
        shown[[2L]], shown[[3L]],
        "Trials per person to score individuals", shown[[4L]],
        "Data sets simulated for the recovery", shown[[5L]],
        "Tested in bmm", info$bmm_version, "on", day
      ),
      info = case
    )
    # under the title, above the verdict
    expect_match(card_visible_text(out), paste(
      base$plan$model_name, "version simple, activation laplace", shown[[2L]]
    ), fixed = TRUE, info = case)
    expect_identical(
      card_unexplained_numbers(out, shown[[1L]]), character(),
      info = case
    )
  }
  # the last one has no recovery: no panel, and a sentence in their place
  expect_match(
    card_visible_text(out),
    paste(
      "Results by design There are none: the recovery, which every design",
      "needs, has no result for this plan (failed)."
    ),
    fixed = TRUE
  )
  expect_match(card_part(out, "recovery")$text, "Failed : cell 3 stopped")
})

test_that("a result without numbers or verdicts renders and says why", {
  skip_card_render()
  dir <- withr::local_tempdir()
  whole <- mock_validation(
    readoff_validation_plan(), dir, validation_mock_fitter()
  )
  # the order in which a run computes them: an error leaves the later ones out
  fields <- c(
    "reference_trials", "compared_cell", "numbers", "guidance", "verdicts"
  )
  cases <- lapply(stats::setNames(nm = c(fields, "headline")), function(step) {
    result <- whole
    result[fields[seq_along(fields) >= match(step, fields, nomatch = 6L)]] <-
      NULL
    result$headline <- list(
      state = "incomplete", stages = character(),
      text = "incomplete (no verdicts: boom )"
    )
    result
  })
  # and from a run of its own, in which the numbers fail
  failed_run <- function() {
    local_mocked_bindings(card_numbers = function(result) stop("boom"))
    suppressWarnings(mock_validation(
      readoff_validation_plan(), withr::local_tempdir(),
      validation_mock_fitter()
    ))
  }
  cases$run <- failed_run()
  expect_null(cases$run$numbers)
  for (case in names(cases)) {
    out <- file.path(dir, "card.html")
    render_card(cases[[case]], out)
    expect_match(
      card_part(out, "Incomplete")$text,
      paste(
        "^Incomplete No verdict yet: boom[.] Trials per person to score",
        "individuals",
        if (case == "headline") "20 for" else "not judged for"
      ),
      info = case
    )
    recovery <- card_part(out, "recovery")$text
    judged <- grepl("Criteria of this check", recovery, fixed = TRUE)
    unknown <- grepl(
      "The verdicts of this check could not be computed.", recovery,
      fixed = TRUE
    )
    expect_identical(c(judged, unknown), (case == "headline") == c(TRUE, FALSE),
      info = case
    )
    # what was computed is there
    expect_length(card_data(out)$fits, 4L)
    expect_identical(
      is.null(card_data(out)$change), is.null(cases[[case]]$numbers),
      info = case
    )
    # and no sentence is left without what it speaks of
    text <- card_visible_text(out)
    expect_no_match(
      text, "Criterion: [.]|the table above gives", info = case
    )
    # a comparison that failed is stored like one that was not asked for
    expect_match(
      text, "holds no comparison with an earlier one", fixed = TRUE, info = case
    )
  }
})

test_that("a stale check shows nothing of the inputs it was made from", {
  skip_card_render()
  dir <- withr::local_tempdir()
  plan <- function(reps) {
    plan <- small_validation_plan(reps = reps)
    plan$sections <- list(list(title = "Mixture weights", numbers = "recovery"))
    plan
  }
  first <- mock_validation(plan(2L), dir, validation_mock_fitter())
  result <- suppressWarnings(mock_validation(
    plan(3L), dir, validation_mock_fitter(),
    refit = "never", previous = first
  ))
  stale <- result$stages$stage[result$stages$status == "stale"]
  expect_true(all(c("recovery", "computation") %in% stale))
  # the result keeps what it was made from
  expect_false(is.null(result$recovery))
  out <- file.path(dir, "card.html")
  render_card(result, out)
  text <- card_visible_text(out)
  expect_match(
    text,
    paste(
      "No verdict yet: 4 required checks have no result for this plan. Stale:",
      "Parameter recovery, Computation, Identifiability and Individual",
      "differences."
    ),
    fixed = TRUE
  )
  expect_match(
    text,
    paste(
      "Results by design There are none: the recovery, which every design",
      "needs, has no result for this plan (stale)."
    ),
    fixed = TRUE
  )
  expect_match(
    text, "\u2013 the recovery has no result for this plan (stale)",
    fixed = TRUE
  )
  expect_match(
    card_part(out, "recovery")$text,
    "of the run, ran in [0-9.e-]+ seconds, read from an earlier run[.]$"
  )
  # neither an estimate nor a number of the old fits, in the page or its data
  for (pattern in c(
    "contained in", "[-0-9.]+ \\([-0-9.]+ to [-0-9.]+\\)", "of [0-9]+ passed",
    "by design \\("
  )) {
    expect_no_match(text, pattern, info = pattern)
  }
  data <- card_data(out)
  expect_null(data$fits)
  expect_null(data$change)
  expect_match(
    card_part(out, "Mixture weights")$text,
    "The result has no numbers for this section."
  )
  # the comparison with the earlier run leaves them out as well
  compared <- result$changes[!result$changes$stage %in% stale, ]
  expect_lt(nrow(compared), nrow(result$changes))
  expect_match(
    text,
    sprintf(
      "%d of %d numbers compared", sum(compared$moved, na.rm = TRUE),
      sum(!is.na(compared$moved))
    ),
    fixed = TRUE
  )
  # the calibration ran under this plan, and shows its result
  expect_length(data$curves, 4L)
})

# The read-off run with values that differ from row to row and from design to
# design, so that a value in another's place is another value
distinct_card <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      result <- mock_validation(
        readoff_validation_plan(), tempfile("bmmtools-card-"),
        validation_mock_fitter()
      )
      fits <- result$recovery
      k <- seq_len(nrow(fits))
      off <- 0.004 * k * cos(k)
      fits$estimate <- fits$true_value + off * fits$true_value
      fits$ci_low <- fits$estimate - 0.01 - 0.003 * k
      fits$ci_high <- fits$estimate + 0.03 + 0.005 * k
      fits$covered <- fits$ci_low <= fits$true_value &
        fits$ci_high >= fits$true_value
      result$recovery <- fits
      result$numbers <- card_numbers(result)
      power <- result$numbers$metric == "power"
      result$numbers$value[power] <- c(0.1, 0.3, 0.6, 0.9)
      # in one design the sampler's three outcomes, each another number of times
      sampler <- which(result$numbers$condition %in% "8 x 20")
      counts <- c(
        n_cells = 6, n_converged = 3, n_low_ess_only = 2,
        n_failed_rhat_divergent = 1
      )
      at <- match(names(counts), result$numbers$metric[sampler])
      result$numbers$value[sampler[at]] <- counts
      result$guidance <- card_guidance(result)
      # the criteria of one check, no two alike and most not judged as the first
      rows <- which(result$verdicts$stage == "recovery")
      result$verdicts$pass[rows] <- c(TRUE, FALSE, NA, TRUE, FALSE)
      result$verdicts$shown[rows] <- c("61%", "62%", "0.63", "64%", "65")
      result$verdicts$note[rows] <- c(NA, "one", "two", NA, "three")
      out <- tempfile("bmmtools-card-", fileext = ".html")
      render_card(result, out)
      cache <<- list(result = result, out = out)
    }
    cache
  }
})

# The design of a recovery row, "8 x 10", from the grid's row it names
design_of <- function(result, condition) {
  grid <- result$plan$grid
  paste(grid$n_subjects, "x", grid$n_trials)[
    as.integer(sub("row-", "", condition, fixed = TRUE))
  ]
}

test_that("the criteria of a check stand row by row as they were judged", {
  skip_card_render()
  card <- distinct_card()
  verdicts <- card$result$verdicts
  for (stage in c("sbc", "recovery", "identifiability", "data_requirements")) {
    rows <- verdicts[verdicts$stage == stage, ]
    word <- ifelse(rows$pass, "Passed", "Not passed")
    expected <- cbind(
      ifelse(is.na(rows$note), rows$label, paste(rows$label, rows$note)),
      rows$shown, rows$needed, ifelse(is.na(word), "Not judged", word)
    )
    shown <- card_table_rows(card_part(card$out, stage)$html)
    expect_identical(
      do.call(rbind, shown),
      rbind(c("Criterion", "Result", "Needed", "Verdict"), expected),
      info = stage
    )
  }
})

test_that("the charts of the estimates draw the stored fits", {
  skip_card_render()
  card <- distinct_card()
  data <- card_data(card$out)
  keys <- vapply(data$designs, `[[`, "", "key")
  drawn <- do.call(rbind, lapply(data$fits, function(chart) {
    sets <- as.data.frame(lapply(chart$sets, unlist))
    place <- sets$design + 1L
    data.frame(
      level = chart$level, term = chart$term, design = keys[place],
      replication = as.integer(sets$set), estimate = sets$estimate,
      ci_low = sets$low, ci_high = sets$high,
      true_value = unlist(chart$truth)[place], covered = sets$covered == 1,
      text = sets$text
    )
  }))
  fits <- as.data.frame(card$result$recovery)
  fits <- fits[fits$level %in% c("population", "sd"), ]
  fits$design <- design_of(card$result, fits$condition)
  by_place <- function(rows) {
    rows <- rows[order(rows$level, rows$term, rows$design, rows$replication), ]
    rownames(rows) <- NULL
    rows
  }
  drawn <- by_place(drawn)
  fits <- by_place(fits)
  expect_equal(drawn[-10L], fits[names(drawn)[-10L]], tolerance = 1e-4)
  # a tooltip and the table say the same as the chart draws
  said <- regmatches(drawn$text, gregexpr("-?[0-9][-0-9.e]*", drawn$text))
  expect_equal(
    matrix(as.numeric(unlist(said)), ncol = 3L, byrow = TRUE),
    unname(as.matrix(fits[c("estimate", "ci_low", "ci_high")])),
    tolerance = 0.005
  )
  # the table marks the intervals without the true value, and no other
  expect_setequal(fits$covered, c(TRUE, FALSE))
  html <- card_part(card$out, "What went in, what came back")$html
  tables <- regmatches(
    html, gregexpr("(?s)<table.*?</table>", html, perl = TRUE)
  )[[1L]]
  printed <- lapply(tables, function(table) {
    rows <- do.call(rbind, card_table_rows(table))
    cells <- rows[-1L, -(1:2), drop = FALSE]
    designs <- gsub(" \u00d7 ", " x ", rows[-1L, 1L], fixed = TRUE)
    stats::setNames(
      as.vector(cells),
      paste(rep(rows[1L, -(1:2)], each = nrow(cells)), designs, rows[-1L, 2L])
    )
  })
  names(printed) <- c("population", "sd")
  for (level in names(printed)) {
    at <- fits$level == level
    expect_mapequal(
      printed[[level]],
      stats::setNames(
        paste0(drawn$text[at], ifelse(fits$covered[at], "", " misses")),
        paste(fits$term, fits$design, fits$replication)[at]
      )
    )
  }
})

test_that("the sampler's panel counts and marks the fits of each design", {
  skip_card_render()
  card <- distinct_card()
  html <- card_part(card$out, "Does the sampler work reliably?")$html
  box <- regmatches(html, regexpr(
    "(?s)<div data-design=\"8 x 20\">.*?</p>", html,
    perl = TRUE
  ))
  expect_match(
    card_visible_text(html = box), "3 of 6 passed, 2 low ESS, 1 failed",
    fixed = TRUE
  )
  marks <- regmatches(box, gregexpr("<i class=\"[a-z]+\"", box))[[1L]]
  expect_identical(
    gsub("<i class=|\"", "", marks),
    rep(c("passed", "low", "failed"), c(3L, 2L, 1L))
  )
})

test_that("the design charts draw the summaries of the stored fits", {
  skip_card_render()
  card <- distinct_card()
  change <- as.data.frame(lapply(card_data(card$out)$change, unlist))
  fits <- as.data.frame(card$result$recovery)
  fits$design <- design_of(card$result, fits$condition)
  miss <- function(x) x$estimate - x$true_value
  measures <- list(
    coverage = function(x) mean(x$covered), bias = function(x) mean(miss(x)),
    rmse = function(x) sqrt(mean(miss(x)^2)),
    ci_width = function(x) mean(x$ci_high - x$ci_low),
    # in a typical single study
    r_median = function(x) {
      stats::median(vapply(split(x, x$replication), function(study) {
        stats::cor(study$estimate, study$true_value)
      }, numeric(1)))
    }
  )
  # of two parameters in four designs: four measures of the population means and
  # of the SDs, and coverage, error and median r of the subjects
  expect_identical(nrow(change), (4L + 4L + 3L) * 2L * 4L)
  for (i in seq_len(nrow(change))) {
    row <- change[i, ]
    at <- fits$level == row$level & fits$term == row$term &
      fits$design == row$design
    value <- measures[[row$metric]](fits[at, ])
    case <- paste(row$level, row$term, row$design, row$metric)
    expect_equal(row$value, value, tolerance = 1e-4, info = case)
    expect_equal(as.numeric(sub(" .*", "", row$text)), value,
      tolerance = 0.01, info = case
    )
  }
})

test_that("a shaded table gives the value of its parameter and design", {
  skip_card_render()
  card <- distinct_card()
  numbers <- card$result$numbers
  cases <- list(
    list("Can I measure individual people?", "r_median", 1),
    list("Can I detect correlations between parameters?", "power", 100)
  )
  for (case in cases) {
    rows <- card_table_rows(card_part(card$out, case[[1L]])$html)
    designs <- gsub(" \u00d7 ", " x ", rows[[1L]][-1L], fixed = TRUE)
    expect_length(designs, 4L)
    for (row in rows[-1L]) {
      term <- sub(" \u2013 ", "__", row[[1L]], fixed = TRUE)
      stored <- numbers[numbers$metric == case[[2L]] & numbers$term == term, ]
      expect_equal(
        as.numeric(sub("%? .*", "", row[-1L])),
        case[[3L]] * stored$value[match(designs, stored$condition)],
        tolerance = 0.002, info = paste(case[[2L]], term)
      )
    }
  }
})

test_that("each calibration curve is drawn from the ranks of its variable", {
  skip_card_render()
  card <- distinct_card()
  curves <- card_data(card$out)$curves
  stats <- card$result$sbc$stats
  expect_setequal(names(curves), unique(stats$variable))
  for (variable in names(curves)) {
    curve <- curves[[variable]]
    ranks <- stats[stats$variable == variable, ]
    z <- unlist(curve$z)
    # the share of ranks at or below each point, less the share expected there
    share <- vapply(z, function(at) {
      # the page rounds the points, which are sixtieths
      mean(ranks$rank / (ranks$max_rank + 1) < at - 1e-4)
    }, numeric(1))
    expect_equal(
      unlist(curve$line), share - z,
      tolerance = 1e-4, info = variable
    )
    # uniform ranks are as likely too low at z as too high at 1 - z, so the
    # upper limit is the lower one turned around
    low <- unlist(curve$low)
    expect_true(all(low <= 0) && any(low < 0), info = variable)
    expect_equal(
      unlist(curve$high), -rev(low),
      tolerance = 1e-4, info = variable
    )
  }
  # a chart is headed by the name of the variable it draws
  html <- card_part(card$out, "sbc")$html
  facets <- regmatches(html, gregexpr(
    "(?s)<div class=\"facet\">.*?data-curve=\"[^\"]*\"", html,
    perl = TRUE
  ))[[1L]]
  drawn <- sub("(?s).*data-curve=\"([^\"]*)\"", "\\1", facets, perl = TRUE)
  expect_setequal(drawn, names(curves))
  heads <- sub("(?s).*<h5>(.*?) <span.*", "\\1", facets, perl = TRUE)
  expect_identical(
    heads, vapply(drawn, function(v) curves[[v]]$name, "", USE.NAMES = FALSE)
  )
})

test_that("the reading help of the calibration curves gives the right side", {
  skip_card_render()
  # draws that all lie above the value simulated, an estimate too high, give
  # it the lowest rank
  high <- posterior::as_draws_matrix(matrix(1:9, dimnames = list(NULL, "x")))
  rank <- SBC::calculate_ranks_draws_matrix(c(x = 0), high)
  expect_identical(as.numeric(rank), 0)
  card <- rerender(function(result) {
    at <- result$sbc$stats$variable == "b_kappa_Intercept"
    result$sbc$stats$rank[at] <- 0L
    result$numbers <- card_numbers(result)
    result
  })
  curve <- card_data(card$out)$curves[["b_kappa_Intercept"]]
  line <- unlist(curve$line)
  expect_true(any(line > unlist(curve$high)))
  expect_false(any(line < unlist(curve$low) - 1e-6))
  expect_match(
    card_part(card$out, "sbc")$text,
    paste(
      "A line that leaves it at the top means the model tends to estimate too",
      "high; at the bottom, too low;"
    ),
    fixed = TRUE
  )
})

test_that("the page is complete without its script and loads nothing", {
  skip_card_render()
  card <- rendered()
  html <- card$html
  # what a browser would fetch: no address and no file, only data in the page
  loaded <- regmatches(html, gregexpr(
    "(?<=[\\s<])(src|href|action|data)=\"[^\"]*\"", html,
    perl = TRUE
  ))[[1L]]
  expect_identical(
    grep("=\"(#|data:text/css)", loaded, value = TRUE, invert = TRUE),
    character()
  )
  requests <- c(
    "@import", "url\\((?!data:)", "\\bfetch\\(", "XMLHttpRequest",
    "\\bimport[\\s(]"
  )
  for (pattern in requests) {
    expect_no_match(html, pattern, perl = TRUE, info = pattern)
  }

  page <- gsub("(?s)<script.*?</script>", "", html, perl = TRUE)
  text <- card_visible_text(html = page)
  expect_match(text, "Not validated 1 of 4 checks", fixed = TRUE)
  # every criterion stands in the page itself
  verdicts <- card$result$verdicts
  for (i in seq_len(nrow(verdicts))) {
    expect_match(
      text, gsub("\\s+", " ", verdicts$criterion[[i]]),
      fixed = TRUE, info = verdicts$stage[[i]]
    )
  }
  # every estimate of the recovery, and every number by design
  fits <- card_part(card$out, "What went in, what came back")$html
  recovery <- card$result$recovery
  recovery <- recovery[recovery$level %in% c("population", "sd"), ]
  sets <- unique(recovery[c("level", "condition", "replication")])
  expect_length(
    gregexpr("<tr data-design=", fits, fixed = TRUE)[[1L]], nrow(sets)
  )
  # what only the script can serve is not shown, and the page says why
  expect_match(page, "html:not(.js) .scripted", fixed = TRUE)
  expect_match(page, "id=\"filter\" class=\"filter scripted\"", fixed = TRUE)
  expect_match(
    page, "<noscript>.*The tables hold the same numbers.*</noscript>"
  )
  expect_no_match(page, "<table[^>]*(hidden|scripted)")
})

test_that("markup in a name or message is text, on the page and in the data", {
  skip_card_render()
  skip_if_not_installed("jsonlite")
  odd <- "k</script><b>o</b>&`d`"
  message <- "<i>stopped</i> & `gone`"
  # what a plan, a run and its verdicts hold as free text
  tag <- function(field) sprintf("<u>%s</u>", field)
  in_plan <- function(...) {
    function(result, x) {
      result$plan[[c(...)]] <- x
      result
    }
  }
  in_verdict <- function(column) {
    function(result, x) {
      result$verdicts[[column]][result$verdicts$stage == "recovery"][1L] <- x
      result
    }
  }
  marked <- list(
    owner = in_plan("owner"), version = in_plan("version"),
    defaults = in_plan("defaults"), backend = in_plan("sampler", "backend"),
    reason = in_plan("reference_trials_reason"),
    generator = function(result, x) {
      result$generator <- x
      result
    },
    cpu = function(result, x) {
      result$run_info$cpu_model <- x
      result
    },
    prior = function(result, x) {
      result$plan$sbc$prior$prior[[1L]] <- x
      result
    },
    citation = function(result, x) {
      result$plan$model$citation <- x
      result
    },
    headline = function(result, x) {
      result$headline$text <- x
      result
    },
    note = in_verdict("note"), criterion = in_verdict("criterion"),
    label = in_verdict("label"), shown = in_verdict("shown"),
    needed = in_verdict("needed")
  )
  card <- rerender(function(result) {
    rename <- function(x) replace(x, x %in% "kappa", odd)
    result$recovery$term <- rename(result$recovery$term)
    result$numbers$term <- rename(result$numbers$term)
    names(result$plan$pars) <- rename(names(result$plan$pars))
    result$plan$model$name <- paste("Model", odd)
    result$plan$sections[[1L]]$title <- odd
    at <- result$stages$stage == "agreement"
    result$stages$reason[at] <- message
    for (field in names(marked)) {
      result <- marked[[field]](result, tag(field))
    }
    result
  })
  html <- card_html(card$out)
  page <- card_visible_text(html = html)
  expect_match(page, paste("Validation card Model", odd), fixed = TRUE)
  expect_match(page, paste(odd, "true value"), fixed = TRUE)
  expect_match(page, paste(odd, "Model section", odd), fixed = TRUE)
  # a message sets what stands between backticks as code
  expect_match(
    card_part(card$out, "agreement")$text,
    "Not applicable : <i>stopped</i> & gone",
    fixed = TRUE
  )
  for (raw in c("<b>o</b>", "<i>stopped</i>")) {
    expect_no_match(html, raw, fixed = TRUE)
  }
  for (field in names(marked)) {
    expect_match(page, tag(field), fixed = TRUE, info = field)
    expect_no_match(html, tag(field), fixed = TRUE, info = field)
  }
  # the data element ends where the template ends it, and gives the name back
  data <- card_data(card$out)
  expect_true(odd %in% unlist(data$terms))
  expect_true(odd %in% vapply(data$fits, `[[`, "", "term"))
})

test_that("a calibration whose band cannot be drawn says so, without a chart", {
  skip_card_render()
  drawn <- card_part(rendered()$out, "sbc")$html
  ranked <- rendered()$result$numbers$metric == "outside_band"
  expect_length(gregexpr("data-curve=", drawn)[[1L]], sum(ranked))
  card <- rerender(function(result) {
    at <- which(ranked)[[1L]]
    result$numbers$value[[at]] <- 1 - result$numbers$value[[at]]
    result
  })
  sbc <- card_part(card$out, "sbc")
  expect_match(
    sbc$text,
    paste(
      "The calibration curves are not on this card: the installed SBC gives",
      "another expected range than the one the verdict was read from."
    ),
    fixed = TRUE
  )
  expect_no_match(sbc$html, "data-curve", fixed = TRUE)
  # the verdict and its table stay
  expect_match(sbc$text, "Simulation-based calibration, by parameter")
})

test_that("the card states the headline, the model and the plan", {
  skip_card_render()
  card <- rendered()
  result <- card$result
  text <- card$text
  expect_match(text, result$headline$text, fixed = TRUE)
  expect_match(text, "mixture2p", fixed = TRUE)
  expect_match(text, result$plan$version, fixed = TRUE)
  expect_match(text, substr(result$plan$hash, 1, 8), fixed = TRUE)
  expect_match(text, result$plan$owner, fixed = TRUE)
  expect_match(text, result$run_info$bmm_version[[1L]], fixed = TRUE)
  expect_match(text, result$run_info$brms_version[[1L]], fixed = TRUE)
})

test_that("every stage has its fold, run or not", {
  skip_card_render()
  card <- rendered()
  stages <- card$result$stages
  for (stage in setdiff(stages$stage, "run_record")) {
    expect_match(
      card_part(card$out, stage)$text,
      paste0(
        "Stage \u201c", stages$title[stages$stage == stage], "\u201d of the run"
      ),
      fixed = TRUE, info = stage
    )
  }
  # a stage without a result says why, in its own fold
  reasons <- c(
    model_recovery = "Not built : not run (#6)",
    data_requirements =
      "Not applicable : the grid has no design with 50 subjects",
    agreement = "Not applicable : no reference implementation"
  )
  for (stage in names(reasons)) {
    expect_match(
      card_part(card$out, stage)$text, reasons[[stage]],
      fixed = TRUE, info = stage
    )
  }
})

test_that("the verdicts print their criteria beside them", {
  skip_card_render()
  card <- rendered()
  for (criterion in unique(card$result$verdicts$criterion)) {
    expect_match(card$text, criterion, fixed = TRUE)
  }
  # one "not met" per criterion of a stage that ran and missed it
  ran <- card$result$verdicts$status == "ok"
  failed <- sum(ran & card$result$verdicts$pass %in% FALSE)
  expect_true(failed > 0L)
  shown <- lengths(gregexpr("not met", card$text, fixed = TRUE))
  expect_identical(shown, as.integer(failed))
})

test_that("a number with a Monte Carlo error prints it in brackets", {
  skip_card_render()
  card <- rendered()
  numbers <- card$result$numbers
  at <- numbers$stage == "prior_predictive" & numbers$metric == "floor_rate"
  row <- numbers[at, ][1, ]
  shown <- sprintf(
    "%s (%s)",
    format(signif(row$value, 3), trim = TRUE),
    format(signif(row$mcse, 3), trim = TRUE)
  )
  expect_match(card$text, shown, fixed = TRUE)
})

test_that("the changes section lists the moved rows and the count", {
  skip_card_render()
  card <- rendered()
  changes <- card$result$changes
  expect_match(card$text, "Changes since bmm", fixed = TRUE)
  expect_match(
    card$text,
    sprintf(
      "%d of %d", sum(changes$moved, na.rm = TRUE), attr(changes, "n_compared")
    ),
    fixed = TRUE
  )
  # the rule's multiplier is the comparison's, not typed in the template
  expect_match(
    card$text,
    sprintf(
      "by more than %d times their combined", attr(changes, "mcse_multiplier")
    ),
    fixed = TRUE
  )
})

test_that("each item of the guidance is on the card, median r labelled", {
  skip_card_render()
  # the read-off plan's generator gives the subjects a spread, so the mock's
  # subject estimates have an r to label
  dir <- withr::local_tempdir()
  result <- mock_validation(
    readoff_validation_plan(), dir, validation_mock_fitter()
  )
  # median r set by hand at and around the cut points, each with the string
  # the card must print: three digits, or as many as keep the label
  shown <- c("0.7998 limited", "0.8996 adequate", "0.85 adequate", "0.95 good")
  at <- which(result$numbers$metric == "r_median")
  expect_true(length(at) >= length(shown))
  values <- c(0.79985, 0.8996, 0.85, 0.95)
  result$numbers$value[at] <- rep_len(values, length(at))
  result$guidance <- card_guidance(result)
  out <- file.path(dir, "card.html")
  render_card(result, out)
  people <- card_part(out, "Can I measure individual people?")$text
  for (string in shown) {
    expect_match(people, string, fixed = TRUE, info = string)
  }
  expect_no_match(people, "0.8 limited", fixed = TRUE)
  expect_no_match(people, "0.9 adequate", fixed = TRUE)
  # the SDs the labels hold for, as the plan simulates them
  sds <- result$plan$sds
  expect_match(
    people,
    paste(names(sds), format(signif(sds, 3), trim = TRUE), collapse = ", "),
    fixed = TRUE
  )
  pairs <- card_part(out, "Can I detect correlations between parameters?")$text
  for (section in c(people, pairs)) {
    for (word in c("not met", "Not passed", "not judged", "validated")) {
      expect_no_match(section, word, fixed = TRUE)
    }
    expect_match(section, "do not count for the verdict", fixed = TRUE)
  }
  # the other items stand in the panel of what they measure
  guidance <- result$guidance
  places <- c(
    ci_width = "How the results change with the design",
    n_cells = "Does the sampler work reliably?",
    n_failed_rhat_divergent = "Does the sampler work reliably?",
    n_low_ess_only = "Does the sampler work reliably?"
  )
  for (metric in names(places)) {
    rows <- guidance[
      guidance$metric == metric & guidance$purpose != "correlations",
    ]
    expect_true(nrow(rows) > 0L, info = metric)
    text <- card_part(out, places[[metric]])$text
    for (value in unique(rows$value)) {
      expect_match(
        text, paste0(" ", card_printed(value), " "),
        fixed = TRUE, info = metric
      )
    }
  }
  for (metric in c("power", "false_positive_rate")) {
    rows <- guidance[guidance$metric == metric & !is.na(guidance$value), ]
    for (value in unique(rows$value)) {
      expect_match(
        pairs, paste0(" ", card_printed(100 * value), "%"),
        fixed = TRUE, info = metric
      )
    }
  }
  expect_identical(card_unexplained_numbers(out, result), character())
})

test_that("a result stored without guidance renders without its panels", {
  skip_card_render()
  dir <- withr::local_tempdir()
  result <- card_result(dir)
  result$guidance <- NULL
  out <- file.path(dir, "card.html")
  render_card(result, out)
  text <- card_visible_text(out)
  expect_no_match(text, "Can I measure individual people?", fixed = TRUE)
  expect_no_match(text, "Can I detect correlations", fixed = TRUE)
  expect_match(text, "How the results change with the design", fixed = TRUE)
  expect_match(text, "Mixture weights", fixed = TRUE)
})

test_that("a model section prints its title and its numbers", {
  skip_card_render()
  card <- rendered()
  section <- card_part(card$out, "Mixture weights")$text
  # the section names the numbers of the computation stage
  numbers <- card$result$numbers
  shown <- c("n_cells", "n_converged", "median_fit_seconds")
  rows <- numbers[
    numbers$stage == "computation" & numbers$metric %in% shown,
  ]
  expect_setequal(rows$metric, shown)
  for (value in unique(rows$value)) {
    expect_match(section, paste0(" ", value, " "), fixed = TRUE)
  }
})

test_that("the calibration's prior is printed once, with its scope", {
  skip_card_render()
  card <- rendered()
  plan <- card$result$plan
  # the small plan keeps the mixture2p entry's prior and reason
  expect_false(is.null(plan$sbc$prior))
  section <- card_part(card$out, "Prior of the calibration")$text
  for (row in plan$sbc$prior$prior) {
    expect_match(section, row, fixed = TRUE)
    # listed once: the two checks point here instead of repeating them
    expect_length(gregexpr(row, card$text, fixed = TRUE)[[1L]], 1L)
  }
  expect_length(plan$sbc$prior$prior, 3L)
  for (par in c("kappa", "thetat")) {
    expect_match(section, par, fixed = TRUE)
  }
  expect_match(section, plan$sbc$prior_reason, fixed = TRUE)
  expect_no_match(section, "prior: bmm's default priors", fixed = TRUE)
  expect_no_match(section, "No reason was given", fixed = TRUE)
  expect_match(
    section, "the recovery fits under bmm's default priors",
    fixed = TRUE
  )
  link <- "<a href=\"#how-prior\">"
  sbc <- card_part(card$out, "sbc")
  expect_match(sbc$html, paste0(link, "a prior of its own</a>"), fixed = TRUE)
  # the prior check is judged under the same prior, and says so
  pp <- card_part(card$out, "prior_predictive")
  expect_match(
    pp$text, "judged on the draws under the calibration's prior",
    fixed = TRUE
  )
  # Quarto writes the apostrophe as an entity
  expect_match(
    pp$html, paste0(link, "calibration&#39;s prior</a>"),
    fixed = TRUE
  )
})

test_that("a calibration under bmm's defaults says so wherever it is named", {
  skip_card_render()
  card <- render_prior_card(list(prior = NULL))
  expect_null(card$result$plan$sbc$prior)
  section <- card_part(card$out, "Prior of the calibration")$text
  expect_match(
    section, "The calibration's prior: bmm's default priors.",
    fixed = TRUE
  )
  # the entry's reason goes with its prior
  expect_no_match(card$text, "overflows", fixed = TRUE)
  expect_no_match(section, "No reason was given", fixed = TRUE)
  expect_match(
    section, "the recovery fits under bmm's default priors",
    fixed = TRUE
  )
  expect_match(
    card_part(card$out, "sbc")$text, "It runs under bmm's default priors",
    fixed = TRUE
  )
  pp <- card_part(card$out, "prior_predictive")$text
  expect_match(
    pp, "judged on the draws under bmm's default priors.",
    fixed = TRUE
  )
  expect_no_match(pp, "calibration's prior", fixed = TRUE)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("an own prior without a reason is printed, and says it has none", {
  skip_card_render()
  own <- data.frame(
    prior = "normal(1.5, 0.4)", class = "b", coef = "Intercept",
    nlpar = "kappa"
  )
  card <- render_prior_card(list(prior = own))
  expect_null(card$result$plan$sbc$prior_reason)
  section <- card_part(card$out, "Prior of the calibration")$text
  expect_match(section, "normal(1.5, 0.4)", fixed = TRUE)
  expect_match(section, "No reason was given for this prior.", fixed = TRUE)
  expect_no_match(card$text, "overflows", fixed = TRUE)
  expect_no_match(section, "prior: bmm's default priors", fixed = TRUE)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("a prior on dpars names the parameter of each row", {
  # the ezdm prior has three SD rows that differ only in their dpar
  skip_card_render()
  prior <- validation_defaults("ezdm")$sbc$prior
  card <- rerender(function(result) {
    result$plan$sbc$prior <- prior
    result
  })
  section <- card_part(card$out, "Prior of the calibration")$text
  expect_match(section, "Prior Class Parameter (dpar)", fixed = TRUE)
  rows <- paste(prior$prior, prior$class, prior$dpar)
  for (row in rows) expect_match(section, row, fixed = TRUE)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("a bounded brmsprior prints its bound", {
  skip_card_render()
  skip_if_not_installed("brms")
  card <- rerender(function(result) {
    result$plan$sbc$prior <- brms::set_prior(
      "normal(1.5, 0.4)",
      class = "b", coef = "Intercept", nlpar = "kappa", lb = 0.1
    )
    result
  })
  section <- card_part(card$out, "Prior of the calibration")$text
  expect_match(section, "Parameter (nlpar) Lower bound", fixed = TRUE)
  expect_match(
    section, "normal(1.5, 0.4) b Intercept kappa 0.1",
    fixed = TRUE
  )
  # brms' bookkeeping columns are not the prior
  expect_no_match(section, "(?i)source", perl = TRUE)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("a prior without coef, dpar or nlpar columns prints", {
  skip_card_render()
  card <- rerender(function(result) {
    result$plan$sbc$prior <- data.frame(prior = "normal(0, 0.3)", class = "sd")
    result
  })
  section <- card_part(card$out, "Prior of the calibration")$text
  expect_match(section, "Prior Class normal(0, 0.3) sd", fixed = TRUE)
  expect_no_match(section, "Coefficient", fixed = TRUE)
})

test_that("a stale calibration does not claim the plan's prior ran", {
  skip_card_render()
  card <- rerender(function(result) {
    at <- result$stages$stage %in% c("prior_predictive", "sbc")
    result$stages$status[at] <- "stale"
    result$stages$message[at] <- paste(
      "read under `refit = \"never\"`, made from other inputs or",
      "software versions than this plan's"
    )
    result
  })
  prior <- card_part(card$out, "Prior of the calibration")$text
  expect_match(prior, "may not be the one it ran under", fixed = TRUE)
  expect_match(prior, "The current plan's prior:", fixed = TRUE)
  expect_no_match(prior, "The calibration's prior:", fixed = TRUE)
  for (row in card$result$plan$sbc$prior$prior) {
    expect_match(prior, row, fixed = TRUE)
  }
  expect_match(
    card_part(card$out, "sbc")$text,
    "Stale : read under refit = \"never\" , made from other inputs",
    fixed = TRUE
  )
  expect_match(
    card_part(card$out, "sbc")$text,
    "The current plan runs it under a prior of its own",
    fixed = TRUE
  )
  # the design is the current plan's too
  designs <- c(
    prior_predictive = "3 subjects, 4 trials, 8 draws, ",
    sbc = "4 subjects, 4 trials, 5 simulated data sets, "
  )
  for (stage in names(designs)) {
    expect_match(
      card_part(card$out, stage)$text,
      paste0(
        "The current plan's design and sampler for this check: ",
        designs[[stage]]
      ),
      fixed = TRUE, info = stage
    )
  }
})

test_that("an excluded calibration's prior is listed for the prior check", {
  skip_card_render()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan(
    stages = setdiff(validation_stage_names(), "sbc")
  )
  result <- mock_validation(plan, dir, validation_mock_fitter())
  expect_identical(
    result$stages$status[result$stages$stage == "sbc"], "excluded"
  )
  out <- file.path(dir, "card.html")
  render_card(result, out)
  text <- card_visible_text(out)
  section <- card_part(out, "sbc")$text
  expect_match(section, "Excluded", fixed = TRUE)
  expect_no_match(section, "a prior of its own", fixed = TRUE)
  expect_no_match(section, "design and sampler", fixed = TRUE)
  expect_no_match(section, plan$sbc$prior$prior[[1L]], fixed = TRUE)
  # the prior check drew and was judged under that prior, so the card lists
  # the rows and the reason, without speaking for a calibration
  expect_match(
    card_part(out, "prior_predictive")$text,
    "judged on the draws under the calibration's prior",
    fixed = TRUE
  )
  prior <- card_part(out, "Prior of the calibration")$text
  expect_match(prior, "The calibration's prior:", fixed = TRUE)
  expect_no_match(prior, "A calibration speaks for", fixed = TRUE)
  expect_match(prior, plan$sbc$prior_reason, fixed = TRUE)
  for (row in plan$sbc$prior$prior) {
    expect_match(prior, row, fixed = TRUE)
    # once on the card
    expect_length(gregexpr(row, text, fixed = TRUE)[[1L]], 1L)
  }
  expect_identical(card_unexplained_numbers(out, result), character())
})

test_that("a failed or skipped calibration still names its prior", {
  skip_card_render()
  for (status in c("failed", "skipped")) {
    card <- rerender(function(result) {
      at <- result$stages$stage %in% c("prior_predictive", "sbc")
      result$stages$status[at] <- status
      result$stages$message[at] <- "mock sampler failure"
      result
    })
    sbc <- card_part(card$out, "sbc")$text
    expect_match(
      sbc, paste(tools::toTitleCase(status), ": mock sampler failure"),
      fixed = TRUE
    )
    expect_match(
      sbc, "It was planned under a prior of its own",
      fixed = TRUE, info = status
    )
    prior <- card_part(card$out, "Prior of the calibration")$text
    expect_match(prior, "The calibration's prior:", fixed = TRUE)
    for (row in card$result$plan$sbc$prior$prior) {
      expect_match(prior, row, fixed = TRUE)
    }
    expect_match(prior, "A calibration speaks for", fixed = TRUE)
    designs <- c(
      prior_predictive = "3 subjects, 4 trials, 8 draws, ",
      sbc = "4 subjects, 4 trials, 5 simulated data sets, "
    )
    for (stage in names(designs)) {
      expect_match(
        card_part(card$out, stage)$text,
        paste0(
          "The plan's design and sampler for this check: ", designs[[stage]]
        ),
        fixed = TRUE, info = paste(status, stage)
      )
    }
  }
})

test_that("a prior check that was not judged does not say it was", {
  skip_card_render()
  card <- rerender(function(result) {
    at <- result$verdicts$stage == "prior_predictive"
    result$verdicts$pass[at] <- NA
    result$verdicts$value[at] <- NA_real_
    result$verdicts$shown[at] <- NA
    result$verdicts$note[at] <- "not judged: no floor or ceiling is known"
    result
  })
  pp <- card_part(card$out, "prior_predictive")$text
  expect_no_match(pp, "judged on the draws under", fixed = TRUE)
  expect_match(pp, "The draws were not judged", fixed = TRUE)
  expect_match(pp, "not judged: no floor or ceiling is known", fixed = TRUE)
})

test_that("every number on the card comes from the result", {
  skip_card_render()
  card <- rendered()
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
  # and the card prints numbers at all
  expect_true(length(card_number_tokens(card$text)) > 20L)
})

test_that("a number typed into the template is caught", {
  skip_card_render()
  card <- rendered()
  template <- withr::local_tempfile(fileext = ".qmd")
  lines <- readLines(system.file("card", "card.qmd", package = "bmmtools"))
  writeLines(c(lines, "", "Coverage was 0.731 in the pilot."), template)
  out <- file.path(withr::local_tempdir(), "typed.html")
  render_card(file.path(card$dir, "result.rds"), out, template = template)
  expect_identical(card_unexplained_numbers(out, card$result), "0.731")
})

test_that("a template that writes elsewhere, or an unwritable output, fails", {
  skip_card_render()
  card <- rendered()
  path <- file.path(card$dir, "result.rds")
  template <- withr::local_tempfile(fileext = ".qmd")
  lines <- readLines(system.file("card", "card.qmd", package = "bmmtools"))
  lines <- sub("^format:$", "output-file: other.html\nformat:", lines)
  writeLines(lines, template)
  expect_error(
    render_card(path, tempfile(fileext = ".html"), template = template),
    "wrote no"
  )
  # an output whose directory is a file
  blocker <- withr::local_tempfile()
  writeLines("", blocker)
  # one error that carries the reason, and no warning beside it
  expect_no_warning(expect_error(
    render_card(path, file.path(blocker, "card.html")),
    "Could not write.*Not a directory"
  ))
})

test_that("a run with no earlier result says so, and a path is read", {
  skip_card_render()
  dir <- withr::local_tempdir()
  mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  out <- file.path(dir, "card.html")
  # a directory is read as its result.rds
  render_card(dir, out)
  text <- card_visible_text(out)
  expect_match(text, "holds no comparison with an earlier one", fixed = TRUE)
  expect_identical(
    card_unexplained_numbers(out, readRDS(file.path(dir, "result.rds"))),
    character()
  )
})

test_that("the data requirements print the read-off and its bar", {
  skip_card_render()
  dir <- withr::local_tempdir()
  result <- mock_validation(
    readoff_validation_plan(), dir, validation_mock_fitter()
  )
  out <- file.path(dir, "card.html")
  render_card(result, out)
  section <- card_part(out, "data_requirements")$text
  # the bar is stated as a convention in the fold itself
  expect_match(
    section,
    "The read-off at a lower limit of 0.8 is a convention, not a finding",
    fixed = TRUE
  )
  expect_match(section, "n_trials_at_r_low_0.7", fixed = TRUE)
  expect_match(section, "n_trials_at_r_low_0.9", fixed = TRUE)
  # the row of all parameters: 10, 20 and 40 trials
  expect_match(section, "8 subjects, individual subjects", fixed = TRUE)
  expect_match(section, " all 10 20 40 ", fixed = TRUE)
  expect_identical(card_unexplained_numbers(out, result), character())
})

test_that("a bar no design reaches keeps its column of dashes", {
  skip_card_render()
  dir <- withr::local_tempdir()
  result <- mock_validation(
    readoff_validation_plan(criteria = list(read_off_r_low = 0.95)), dir,
    validation_mock_fitter()
  )
  out <- file.path(dir, "card.html")
  render_card(result, out)
  section <- card_part(out, "data_requirements")$text
  expect_match(section, "Trials for r of 0.95", fixed = TRUE)
  expect_match(section, "n_trials_at_r_low_0.95", fixed = TRUE)
  expect_match(section, " all 10 40 \u2013 ", fixed = TRUE)
  # the criterion says it too, in place of a number
  expect_match(
    section, " not reached reached in the grid Not passed",
    fixed = TRUE
  )
})

# the number check

test_that("the visible text decodes entities and smart quotes", {
  file <- withr::local_tempfile(fileext = ".html")
  writeLines(c(
    "<html><head><title>9</title><style>p {margin: 3px}</style></head>",
    "<body><script>var x = 4;</script>",
    "<p>r_low &gt;= 0.80 &amp; SBC\u2019s band&nbsp;ok</p></body></html>"
  ), file)
  expect_identical(
    trimws(card_visible_text(file)), "r_low >= 0.80 & SBC's band ok"
  )
})

test_that("number tokens skip names, versions and issue numbers", {
  text <- paste(
    "mixture2p at bmm 1.4.1, see #17 and D83; coverage 0.95 (0.069),",
    "z -1.2, p = 1.07e-05, 6 x 20, 95%, r_low"
  )
  expect_identical(
    card_number_tokens(text),
    c("0.95", "0.069", "-1.2", "1.07e-05", "6", "20", "95")
  )
})

test_that("the numbers of the calibration's prior rows are explained", {
  # the card prints the rows; their numbers are typed by the plan, not by
  # the template
  file <- withr::local_tempfile(fileext = ".html")
  writeLines("<html><body><p>normal(7.31, 0.0613)</p></body></html>", file)
  result <- list(
    plan = list(sbc = list(prior = data.frame(prior = "normal(7.31, 0.0613)"))),
    headline = list(text = "")
  )
  expect_identical(card_unexplained_numbers(file, result), character())
  result$plan$sbc$prior <- NULL
  expect_setequal(card_unexplained_numbers(file, result), c("7.31", "0.0613"))
})

test_that("a phrase is explained by its own numbers, together or not at all", {
  # two data sets of one parameter: the second interval misses 1.5
  recovery <- data.frame(
    level = "population", term = "drift", condition = "row-1",
    replication = 1:2, estimate = c(1.512, 1.28), ci_low = c(1.31, 1.05),
    ci_high = c(1.72, 1.4976), true_value = 1.5, covered = c(TRUE, FALSE)
  )
  attr(recovery, "ci_level") <- 0.95
  result <- list(
    recovery = recovery, headline = list(text = ""),
    verdicts = data.frame(
      stage = "recovery", status = "ok", gates = TRUE, value = 0.933
    )
  )
  phrases <- c(
    "1.28 (1.05 to 1.498)", "1.51 (1.31 to 1.72)",
    "true value 1.5, contained in 1 of 2 intervals", "(2 rows)", "93.3%",
    "About 95 of 100 intervals"
  )
  # the limits of another fit, another count, share or level
  wrong <- c(
    "1.28 (1.31 to 1.72)", "1.51 (1.31 to 1.73)",
    "true value 1.5, contained in 2 of 2 intervals", "(3 rows)", "94.3%",
    "About 90 of 100 intervals"
  )
  file <- withr::local_tempfile(fileext = ".html")
  writeLines(paste0("<p>", c(phrases, wrong), "</p>"), file)
  expect_setequal(card_unexplained_numbers(file, result), wrong)
})

test_that("a token is explained by a value it rounds", {
  expect_true(card_token_explained("0.95", 0.9512))
  expect_true(card_token_explained("1.07e-05", 1.0678e-05))
  expect_true(card_token_explained("95", 0.95 * 100))
  expect_false(card_token_explained("0.731", c(0.7, 0.74)))
  expect_false(card_token_explained("3", numeric()))
  expect_true(card_token_explained("22000", 21987))
  expect_false(card_token_explained("22000", 22600))
  expect_false(card_token_explained("22", 21.4))
  expect_true(card_token_explained("0", 0.3))
  expect_false(card_token_explained("0", 0.6))
})

test_that("the calibration prints the rule, its reason and the counts", {
  skip_card_render()
  # refuses the first data set it sees and keeps every later one, so
  # n_rejected is 1 on any build, whatever the run draws before the rule
  rule <- function(data) {
    if (seen) {
      return(TRUE)
    }
    seen <<- TRUE
    FALSE
  }
  # parented to the namespace: the plan is saved with the result, and a
  # function reaching the attached package makes serialize() warn
  state <- new.env(parent = asNamespace("bmmtools"))
  state$seen <- FALSE
  environment(rule) <- state
  card <- render_prior_card(list(
    accept = rule, accept_reason = "The first data set is refused."
  ))
  record <- attr(card$result$sbc, "bmmtools_sbc")$accept
  expect_identical(record$rejected, 1L)
  expect_gt(record$n_rejected, 0L)
  numbers <- card$result$numbers
  counts <- numbers[numbers$stage == "sbc", ]
  expect_identical(
    counts$value[match(c("n_generated", "n_rejected"), counts$metric)],
    as.double(c(record$n_generated, record$n_rejected))
  )
  section <- card_part(card$out, "sbc")$text
  expect_match(section, "The first data set is refused.", fixed = TRUE)
  expect_match(section, "seen <<- TRUE", fixed = TRUE)
  expect_match(
    section,
    sprintf(
      "%d data sets were generated and %d of them refused",
      record$n_generated, record$n_rejected
    ),
    fixed = TRUE
  )
  expect_match(section, "together with its prior draw", fixed = TRUE)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("a calibration without a rule says nothing about one", {
  skip_card_render()
  card <- rendered()
  expect_no_match(card_part(card$out, "sbc")$text, "refused", fixed = TRUE)
  expect_false(any(
    c("n_generated", "n_rejected") %in% card$result$numbers$metric
  ))
})

# posterior checks

test_that("the posterior checks name their sources and their flags", {
  skip_card_render()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  card <- rendered()
  section <- card_part(card$out, "posterior_checks")$text
  software <- attr(card$result$posterior_checks, "software")
  expect_match(
    section,
    paste0("Pareto k comes from loo ", software[["loo"]]),
    fixed = TRUE
  )
  expect_match(
    section,
    paste0(
      "prior sensitivity comes from priorsense ", software[["priorsense"]]
    ),
    fixed = TRUE
  )
  expect_match(section, "the ppp() of bmm", fixed = TRUE)
  # check_prior_sensitivity_valfit() flags the first parameter, kappa
  expect_match(
    section,
    paste(
      "priorsense flags b_kappa_Intercept at 5 \u00d7 10",
      "(potential prior-likelihood conflict)"
    ),
    fixed = TRUE
  )
  expect_match(
    section, "observables a posterior predictive check compares are y"
  )
  # check_loo_valfit() gives ten observations per subject
  expect_no_match(section, "Each observation of this model is one subject")
})

test_that("a model whose rows are subjects says why its Pareto k are high", {
  skip_card_render()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  dir <- withr::local_tempdir()
  result <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  loo <- result$posterior_checks$loo
  loo$n_obs <- loo$n_subjects
  loo$n_k_high <- loo$n_subjects
  loo$share_k_high <- 1
  result$posterior_checks$loo <- loo
  # the sensitivity of 6 x 20 failed, and 5 x 10 flags nothing
  sens <- result$posterior_checks$sensitivity
  sens$diagnosis <- ifelse(sens$condition == "6 x 20", NA, "-")
  sens$prior_sensitivity[sens$condition == "6 x 20"] <- NA
  sens$likelihood_sensitivity[sens$condition == "6 x 20"] <- NA
  result$posterior_checks$sensitivity <- sens
  result$numbers <- card_numbers(result)
  result$verdicts <- verdict_table(result)
  out <- file.path(dir, "card.html")
  render_card(result, out)
  section <- card_part(out, "posterior_checks")$text
  expect_match(
    section,
    paste(
      "Each observation of this model is one subject: leaving one out",
      "removes a subject"
    ),
    fixed = TRUE
  )
  expect_match(
    section, "priorsense flags no parameter in the designs it measured.",
    fixed = TRUE
  )
  expect_match(
    section,
    paste(
      "priorsense gives no sensitivity at 6 \u00d7 20; the note column of the",
      "stored sensitivity table of the posterior checks says why."
    ),
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(out, result), character())
})

test_that("the posterior checks name only the designs with a stored fit", {
  skip_card_render()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  dir <- withr::local_tempdir()
  result <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  result$posterior_checks[] <- lapply(
    result$posterior_checks,
    function(rows) rows[rows$condition == "5 x 10", , drop = FALSE]
  )
  result$numbers <- card_numbers(result)
  result$verdicts <- verdict_table(result)
  out <- file.path(dir, "card.html")
  render_card(result, out)
  section <- card_part(out, "posterior_checks")$text
  expect_match(
    section,
    paste(
      "The checks read one stored fit at each of 5 \u00d7 10; the other",
      "designs have no stored fit, and nothing is judged."
    ),
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(out, result), character())
})

test_that("the card names a judging bmmtools other than the run's", {
  skip_card_render()
  dir <- withr::local_tempdir()
  result <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  run <- result$run_info$bmmtools_version[[1L]]
  first <- result$headline$text
  cases <- list(
    absent = list(judged_by = NULL, first = first),
    same = list(judged_by = run, first = first),
    # a development version whose criteria moved between the run and now
    "later build" = list(
      judged_by = run, first = "the run's headline",
      top = "A later build of that version judges it here, and its criteria",
      listed = paste0("Judged by bmmtools ", run, ", a later build"),
      meant = "is judged here by a later build of that version. Criteria that"
    ),
    other = list(
      judged_by = "99.0.0", first = first,
      top = "bmmtools 99.0.0 judges it here, and its criteria",
      listed = "Judged by bmmtools 99.0.0",
      meant = "is judged here by bmmtools 99.0.0. Criteria that"
    )
  )
  for (case in names(cases)) {
    shown <- !is.null(cases[[case]]$top)
    judged <- result
    judged["judged_by"] <- list(cases[[case]]$judged_by)
    judged$run_headline <- utils::modifyList(
      result$headline, list(text = cases[[case]]$first)
    )
    out <- file.path(dir, paste0(case, ".html"))
    render_card(judged, out)
    text <- card_visible_text(out)
    section <- card_part(out, "Software, machine and time")$text
    for (words in c("Judged by", "When it was run", "is judged here by")) {
      expect_identical(
        grepl(words, text, fixed = TRUE), shown,
        info = paste(case, words)
      )
    }
    if (shown) {
      expect_match(section, cases[[case]]$listed, fixed = TRUE, info = case)
      expect_match(text, cases[[case]]$meant, fixed = TRUE, info = case)
      expect_match(text, paste0(
        "When it was run, bmmtools ", run, " judged it: ", cases[[case]]$first,
        ". ", cases[[case]]$top
      ), fixed = TRUE, info = case)
    }
    # the run's own version is printed whatever judged it
    expect_match(section, paste("bmmtools", run), fixed = TRUE, info = case)
    expect_identical(
      card_unexplained_numbers(out, judged), character(),
      info = case
    )
  }
})

test_that("a re-judged stored card prints the reference design and guidance", {
  skip_card_render()
  path <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  path <- file.path(path, "mixture2p.rds")
  skip_if_not(file.exists(path), "the stored cards are not in this checkout")
  result <- rejudge_validation(readRDS(path))
  run <- result$run_info$bmmtools_version[[1L]]
  skip_if(identical(result$judged_by, run), "bmmtools is the run's version")
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(result, out)
  text <- card_visible_text(out)

  expect_match(
    text,
    paste(
      "Reference design 100 trials and more",
      "(the grid's second number of trials)"
    ),
    fixed = TRUE
  )
  expect_match(
    text, paste("Judged by bmmtools", result$judged_by),
    fixed = TRUE
  )
  expect_match(text, "Can I measure individual people?", fixed = TRUE)
  # the three checks that do not gate the headline unless a plan says so
  expect_match(
    text,
    paste(
      "Reported without counting for the verdict, by default: Prior",
      "predictive check, Identifiability, Data requirements."
    ),
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(out, result), character())
})

# the benchmark

test_that("a benchmark gets a Performance section after Computation", {
  skip_card_render()
  card <- rendered()
  path <- file.path(card$dir, "result.rds")
  stored <- tools::md5sum(path)
  record <- hand_benchmark_record(card$result)
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(path, out, benchmark = record)
  text <- card_visible_text(out)

  # the passed record is not written into the user's result
  expect_identical(tools::md5sum(path), stored)
  expect_identical(readRDS(path), card$result)

  # in the panel on the sampler, below the run's own fits
  section <- card_part(out, "Does the sampler work reliably?")$text
  expect_match(section, "Convergence by design .* Performance ")
  section <- sub(".* Performance A benchmark", "A benchmark", section)
  expect_match(
    section,
    "one data set of 20 subjects by 100 trials (2000 data rows)",
    fixed = TRUE
  )
  # each row from the record by the definitions: microseconds over 1000 are
  # milliseconds, the ESS rates as stored, the speed-up the serial cost over
  # the threaded one (none at one thread), converged runs of recorded runs
  s <- record$summary
  serial_over_threaded <- s$us_per_gradient_median[[1L]] /
    s$us_per_gradient_median[[2L]]
  speedup <- c("–", card_printed(serial_over_threaded))
  runs <- c("3 of 5 runs", "4 of 4 runs")
  for (i in 1:2) {
    row <- paste(
      s$implementation[[i]], s$threads[[i]],
      card_printed(s$us_per_gradient_median[[i]] / 1000),
      card_printed(s$us_per_gradient_warmup_median[[i]] / 1000),
      card_printed(s$ess_bulk_per_chain_sec_sampling_median[[i]]),
      card_printed(s$ess_tail_per_chain_sec_sampling_median[[i]]),
      speedup[[i]], runs[[i]]
    )
    expect_match(section, row, fixed = TRUE, info = s$implementation[[i]])
  }
  # the times are not the record's microseconds
  expect_no_match(
    section, "(?<![.0-9])(1230|1234|617)(?![0-9])",
    perl = TRUE
  )
  expect_match(
    section,
    paste(
      "Machine: Test CPU, 8 cores, load 1.5 at the start and 2.5 at the end,",
      "which includes the benchmark's own chains; CmdStan 2.40.0; 2026-01-01."
    ),
    fixed = TRUE
  )
  expect_no_match(section, "not publishable", fixed = TRUE)
  expect_match(
    section, "(2000 data rows) with each implementation.",
    fixed = TRUE
  )
  expect_match(section, "so above one the threads are faster.", fixed = TRUE)
  expect_match(section, "Speed-up over one thread", fixed = TRUE)
  expect_identical(
    card_unexplained_numbers(out, card$result, record), character()
  )
})

test_that("a record without a speed-up shows neither sentence nor column", {
  skip_card_render()
  card <- rendered()
  # two threads only, as when the one-thread implementation was not run: no
  # row has a speed-up to explain
  record <- hand_benchmark_record(card$result)
  record$summary <- record$summary[2L, ]
  record$summary$speedup <- NA_real_
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(file.path(card$dir, "result.rds"), out, benchmark = record)
  section <- card_part(out, "Does the sampler work reliably?")$text
  expect_match(
    section, "(2000 data rows) with one implementation.", fixed = TRUE
  )
  expect_no_match(section, "(?i)speed-up", perl = TRUE)
  expect_no_match(section, "threads are faster", fixed = TRUE)
  expect_match(
    section, "current:2 2 0.617 0.951 165 133 4 of 4 runs", fixed = TRUE
  )
  expect_identical(
    card_unexplained_numbers(out, card$result, record), character()
  )
})

test_that("failed runs are counted beside the converged ones", {
  skip_card_render()
  card <- rendered()
  record <- hand_benchmark_record(card$result)
  # one run of five failed at one thread; both runs failed at two, so that
  # implementation has no times
  record$summary$n_error <- c(1L, 2L)
  record$summary$n_runs <- c(5L, 2L)
  record$summary$n_converged <- c(3L, 0L)
  timed <- c(
    "us_per_gradient_median", "us_per_gradient_mad",
    "us_per_gradient_warmup_median", "ess_bulk_per_chain_sec_sampling_median",
    "ess_tail_per_chain_sec_sampling_median", "speedup"
  )
  record$summary[2L, timed] <- NA
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(file.path(card$dir, "result.rds"), out, benchmark = record)
  section <- card_part(out, "Does the sampler work reliably?")$text
  expect_match(section, "3 of 5 runs; 1 run failed", fixed = TRUE)
  # no implementation has a speed-up, so the column is not shown
  expect_match(
    section, "current:2 2 – – – – 0 of 2 runs; 2 runs failed",
    fixed = TRUE
  )
  expect_no_match(section, "(?i)speed-up", perl = TRUE)
  expect_identical(
    card_unexplained_numbers(out, card$result, record), character()
  )
})

test_that("an unpublishable benchmark says why, in the singular where one", {
  skip_card_render()
  card <- rendered()
  record <- hand_benchmark_record(
    card$result,
    cores = 1L, load_start = 3, load_end = 3.5, publishable = FALSE,
    unpublishable_reason = "the load at the start (3) exceeds half the 1 cores"
  )
  record$design <- list(n_subjects = 1L, n_trials = 1L)
  record$rows <- 1L
  record$summary <- record$summary[1L, ]
  record$summary$n_runs <- 1L
  record$summary$n_converged <- 1L
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(file.path(card$dir, "result.rds"), out, benchmark = record)
  section <- sub(
    ".* Performance A benchmark", "A benchmark",
    card_part(out, "Does the sampler work reliably?")$text
  )
  expect_match(
    section,
    paste(
      "This benchmark is not publishable: the load at the start (3) exceeds",
      "half the 1 cores. Its numbers describe this machine at that time only."
    ),
    fixed = TRUE
  )
  expect_match(
    section, "one data set of 1 subject by 1 trial (1 data row)",
    fixed = TRUE
  )
  expect_match(section, "1 of 1 run ", fixed = TRUE)
  expect_match(section, "Machine: Test CPU, 1 core, load 3 ", fixed = TRUE)
  expect_no_match(section, "current:2", fixed = TRUE)
  expect_no_match(section, "failed", fixed = TRUE)
  # one serial implementation: no speed-up to explain or to show
  expect_match(section, "(1 data row) with one implementation.", fixed = TRUE)
  expect_no_match(section, "(?i)speed-up", perl = TRUE)
  expect_identical(
    card_unexplained_numbers(out, card$result, record), character()
  )
})

# The lines of the shipped template that make its Performance section
performance_lines <- function(lines) {
  first <- grep("^# the benchmark passed beside the result", lines)
  last <- grep("^sampler_panel <- ", lines) - 1L
  stopifnot(length(first) == 1L, length(last) == 1L)
  first:last
}

test_that("without a benchmark the card has no Performance section", {
  skip_card_render()
  card <- rendered()
  expect_no_match(card$text, "Performance", fixed = TRUE)
  # the template without the section's code renders the same bytes: the
  # section's code prints nothing when no record is given
  lines <- readLines(system.file("card", "card.qmd", package = "bmmtools"))
  at <- performance_lines(lines)
  template <- withr::local_tempfile(fileext = ".qmd")
  writeLines(c(
    lines[seq_len(at[[1L]] - 1L)], "bench <- performance <- NULL",
    lines[-seq_len(max(at))]
  ), template)
  out <- file.path(withr::local_tempdir(), "without.html")
  render_card(file.path(card$dir, "result.rds"), out, template = template)
  bytes <- function(file) readBin(file, "raw", file.size(file))
  expect_identical(bytes(out), bytes(card$out))
})

test_that("the Performance section reads only fields the check requires", {
  # the template cannot call bmmtools, so it names the record's fields
  # itself; a record that passes the check must hold every one of them
  lines <- readLines(system.file("card", "card.qmd", package = "bmmtools"))
  code <- paste(lines[performance_lines(lines)], collapse = "\n")
  read <- function(pattern) {
    unique(sub(".*\\$", "", regmatches(code, gregexpr(pattern, code))[[1L]]))
  }
  fields <- published_benchmark_fields()
  reads <- list(
    summary = read("runs\\$[a-z_]+"),
    machine = read("machine\\$[a-z_]+"),
    design = read("bench\\$design\\$[a-z_]+"),
    record = read("bench\\$[a-z_]+")
  )
  checked <- list(
    summary = c(fields$summary, fields$summary_counts),
    machine = fields$machine,
    design = fields$design,
    record = fields$record
  )
  for (part in names(reads)) {
    expect_true(length(reads[[part]]) > 0L, info = part)
    expect_identical(
      setdiff(reads[[part]], checked[[part]]), character(),
      info = part
    )
  }
})

test_that("a card written to a directory is the only file there", {
  skip_card_render()
  card <- rendered()
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(file.path(card$dir, "result.rds"), out)
  expect_identical(list.files(dirname(out)), "card.html")
})

test_that("your own template gets the result, its contents and the files", {
  skip_card_render()
  card <- rendered()
  template <- withr::local_tempfile(fileext = ".qmd")
  writeLines(c(
    "---", "title: Own card", "params:", "  result: ''", "---", "",
    "```{r}", "#| echo: false",
    "source(\"card-html.R\")", "result <- readRDS(params$result)",
    "cat(result$plan$model_name, listing(c(\"a\", \"b\")), result$card$lead)",
    "```"
  ), template)
  out <- file.path(withr::local_tempdir(), "own.html")
  render_card(file.path(card$dir, "result.rds"), out, template = template)
  expect_match(
    card_visible_text(out),
    "mixture2p a and b 1 of 4 checks that count for the verdict was not passed",
    fixed = TRUE
  )
})

test_that("the card names the reference and the compared fit", {
  skip_card_render()
  skip_if_no_bmm_model("mixture2p")
  result <- mock_validation(
    small_validation_plan(reference = summary_reference()),
    withr::local_tempdir(), validation_mock_fitter()
  )
  out <- withr::local_tempfile(fileext = ".html")
  render_card(result, out)
  text <- paste(card_visible_text(out), collapse = " ")
  expect_match(text, "reference implementation: mixtur 1.2.3", fixed = TRUE)
  expect_match(text, "(source: mixtur)", fixed = TRUE)
  expect_match(text, "mixtur::fit_mixtur()", fixed = TRUE)
  expect_match(text, "dated 2026-10-24", fixed = TRUE)
  expect_match(
    text,
    "replication 1 of the 6 \u00d7 20 design (6 subjects, 20 trials)",
    fixed = TRUE
  )

  # a result stored before the cell was recorded renders without it
  result$compared_cell <- NULL
  render_card(result, out)
  text <- paste(card_visible_text(out), collapse = " ")
  expect_match(text, "reference implementation: mixtur 1.2.3", fixed = TRUE)
  expect_match(text, "is not recorded in this result", fixed = TRUE)
})

test_that("the card prints a reference's text as text and a gap as a dash", {
  skip_card_render()
  skip_if_no_bmm_model("mixture2p")
  reference <- summary_reference()
  reference$version <- c("1.2.3", NA)
  reference$package <- "m&m"
  reference$source <- "@cite R^2^"
  reference$date <- c("", " ")
  reference$call <- "fit(@cite, R^2^, a&amp;b)\n\nsecond paragraph"
  result <- mock_validation(
    small_validation_plan(reference = reference),
    withr::local_tempdir(), validation_mock_fitter()
  )
  out <- withr::local_tempfile(fileext = ".html")
  render_card(result, out)
  text <- paste(card_visible_text(out), collapse = " ")
  # md_escape() keeps `@`, `^` and `&` literal: no citation, no superscript
  expect_match(text, "m&m 1.2.3 (source: @cite R^2^)", fixed = TRUE)
  expect_match(text, "dated –.", fixed = TRUE)
  # the call stays one code span, with no citation or superscript made of
  # it; card_visible_text() decodes the entity, so only its ends are matched
  expect_match(text, "fit(@cite, R^2^, a", fixed = TRUE)
  expect_match(text, "b) second paragraph", fixed = TRUE)
})

# A reference with a local path in each of the five fields that a card and its
# JSON print, and what each reads without it: a file by its name
reference_with_paths <- function() {
  reference <- summary_reference()
  reference$source <- "/Users/someone/papers/source-table.csv"
  reference$package <- "mixtur from /Users/someone/lib/package-build.zip"
  reference$version <- "1.2.3 (/Users/someone/lib/version-note.txt)"
  reference$call <- "fit_mixtur(readRDS(\"/Users/someone/data/trials.rds\"))"
  reference$date <- "2026-10-24, see /Users/someone/log/date-log.txt"
  reference
}
reference_without_paths <- list(
  source = "source-table.csv",
  package = "mixtur from package-build.zip",
  version = "1.2.3 (version-note.txt)",
  call = "fit_mixtur(readRDS(\"trials.rds\"))",
  date = "2026-10-24, see date-log.txt"
)

test_that("the template reads the reference without its local paths", {
  skip_validation_run()
  skip_if_not_installed("quarto")
  skip_if_no_bmm_model("mixture2p")
  dir <- withr::local_tempdir()
  given <- mock_validation(
    small_validation_plan(reference = reference_with_paths()),
    dir, validation_mock_fitter()
  )
  file <- file.path(dir, "result.rds")
  stored <- tools::md5sum(file)
  shown <- card_given(file)
  expect_identical(tools::md5sum(file), stored)

  fields <- names(reference_without_paths)
  for (field in fields) {
    expect_identical(
      unique(shown$plan$reference[[field]]), reference_without_paths[[field]],
      info = field
    )
  }
  # the five fields are all that is replaced, and `card` all that is added
  shown$plan$reference[fields] <- given$plan$reference[fields]
  expect_identical(setdiff(names(shown), names(given)), "card")
  shown$card <- NULL
  expect_equal(shown, readRDS(file))
})

test_that("a card shows no local path of its reference, as its JSON", {
  skip_card_render()
  skip_if_not_installed("jsonlite")
  skip_if_no_bmm_model("mixture2p")
  result <- mock_validation(
    small_validation_plan(reference = reference_with_paths()),
    withr::local_tempdir(), validation_mock_fitter()
  )
  before <- result
  dir <- withr::local_tempdir()
  out <- file.path(dir, "card.html")
  render_card(result, out)
  expect_identical(result, before)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_no_match(html, "someone", fixed = TRUE)
  text <- card_visible_text(out)
  expect_match(text, result$plan$hash, fixed = TRUE)

  json <- file.path(dir, "card.json")
  write_card_summary(result, json)
  agreement <- jsonlite::read_json(json)$agreement
  for (field in names(reference_without_paths)) {
    expect_identical(
      agreement[[field]], list(reference_without_paths[[field]]),
      info = field
    )
    # Pandoc sets the quotes of a text, not of a call, as typographic ones,
    # which card_visible_text() turns back
    expect_match(
      text, reference_without_paths[[field]],
      fixed = TRUE, info = field
    )
  }
})

test_that("a stage the run did not have is said to be not run, nothing more", {
  skip_card_render()
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  # a result of a bmmtools without these stages: identifiability is required
  # and does not gate by default, and the plan lets the posterior checks gate
  absent <- c("identifiability", "posterior_checks")
  at <- result$stages$stage %in% absent
  result$stages$status[at] <- "not built"
  result$stages$message[at] <- result$stages$reason[at] <- "not run yet"
  result[absent] <- NULL
  result$run_info$bmmtools_version <- "0.2.0"
  result$plan$gating <- c(posterior_checks = TRUE)
  result <- rejudge_validation(result)
  out <- withr::local_tempfile(fileext = ".html")
  render_card(result, out)
  text <- card_visible_text(out)
  expect_no_match(text, "not run yet", fixed = TRUE)
  for (stage in absent) {
    section <- card_part(out, stage)$text
    expect_match(
      section, "Not run : the run by bmmtools 0.2.0 had no such stage",
      fixed = TRUE, info = stage
    )
    expect_no_match(section, "for the verdict", fixed = TRUE, info = stage)
  }
  # the lists of what counts name only checks that the run had
  expect_match(
    text,
    "without counting for the verdict, by default: Prior predictive check.",
    fixed = TRUE
  )
  expect_no_match(text, "for the verdict although", fixed = TRUE)
  expect_identical(card_unexplained_numbers(out, result), character())
})

test_that("the card prints the plan's values and the run's time as they are", {
  skip_card_render()
  # whole numbers that three significant digits would change, and a sampler
  # setting that they would turn into 1
  plan <- small_validation_plan(
    grid = data.frame(n_subjects = c(5L, 6L), n_trials = c(10L, 1024L)),
    seed = 2603,
    sampler = list(
      iter = 100000, adapt_delta = 0.9995,
      control = list(max_treedepth = 100000),
      stages = list(2, 3), extra = list(), mixed = list(a = 1, 2)
    )
  )
  dir <- withr::local_tempdir()
  result <- mock_validation(plan, dir, validation_mock_fitter())
  result$verdicts$value[1:4] <- c(123456, 0.123456, 200000.4, 1.234e-7)
  # an instant without a time zone of its own, as Sys.time() records it
  started <- as.POSIXct("2026-01-01 12:00:00", tz = "UTC")
  attr(started, "tzone") <- ""
  result$run_info$timestamp[] <- started
  result$run_info$timestamp[result$run_info$when == "end"] <- started + 3600
  version <- result$run_info$bmmtools_version[[1L]]

  shown <- c(
    seed = "under the seed 2603:",
    "trials in the grid" = " 6 1024 ",
    "reference design" = "1024 trials and more",
    "sampler's owner" = "Sampler settings of the plan",
    "design of the recovery" = "Parameter recovery 2 designs, 2 data sets each",
    iterations = "; iter 100000;",
    "sampler setting" = "; adapt_delta 0.9995;",
    "nested sampler setting" = "; control max_treedepth = 100000;",
    "unnamed list" = "; stages 2, 3;",
    "empty list" = "; extra \u2013;",
    "partly named list" = "; mixed a = 1, 2 ",
    "large number that is not whole" = "value 200000;",
    "small number" = "value 1.23e-07;",
    "grid's owner" = paste(
      "The plan's recovery grid, each design 2 times under the seed 2603:"
    ),
    "tolerance note" = "the criterion allows up to 0.05",
    "whole number" = "value 123456;",
    "rounded estimate" = "value 0.123;",
    started = "Started 2026-01-01 12:00:00 UTC "
  )
  resumed_sentence <- paste(
    "The run was resumed: Started and Seconds are those of its last call.",
    "The time of a check is that of the call that finished it, without fits",
    "read from an earlier call."
  )
  plan_does_not_set <- paste(
    "The plan does not set this share; it is the default of bmmtools",
    version
  )
  judged <- paste0(
    "The run was made with bmmtools ", version,
    " and is judged here by bmmtools 9.9.9."
  )
  # one render per row: the time zone of the rendering machine; whether a
  # stage was read from an earlier run; and, in the second, a result judged
  # by another version under a plan that sets the tolerance, lacks the prior
  # check's entry and lacks the calibration's iterations
  cases <- data.frame(
    tz = c("Pacific/Auckland", "America/New_York"), second = c(FALSE, TRUE)
  )
  seeds <- plan$seeds
  design <- "The plan's design and sampler for this check: "
  for (i in seq_len(nrow(cases))) {
    withr::local_envvar(TZ = cases$tz[[i]])
    second <- cases$second[[i]]
    case_result <- result
    case_result$stages$resumed <- result$stages$stage == "recovery" & second
    if (second) {
      case_result$judged_by <- "9.9.9"
      case_result$plan$criteria$sbc_flagged_fits_max <- 0.05
      case_result$plan$prior_check <- NULL
      case_result$plan$sbc$sampler$iter <- NULL
    }
    # carried by both; only the judged one has a sentence for it
    case_result$run_headline <- list(
      state = "not validated", stages = "sbc", text = "the run's headline"
    )
    out <- file.path(dir, paste0("card-", i, ".html"))
    render_card(case_result, out)
    text <- card_visible_text(out)
    for (case in names(shown)) {
      expect_match(
        text, shown[[case]],
        fixed = TRUE, info = paste(case, cases$tz[[i]])
      )
    }
    present <- c(
      resumed_sentence, judged, "The plan sets this share.", paste0(
        "When it was run, bmmtools ", version, " judged it: the run's headline."
      ), paste0(
        design, "4 subjects, 4 trials, 5 simulated data sets, 2 chains, ",
        "seed ", seeds[["sbc"]], "."
      )
    )
    absent <- c(
      plan_does_not_set, paste0(
        design, "3 subjects, 4 trials, 8 draws, 2 chains, 1000 iterations, ",
        "seed ", seeds[["prior_predictive"]], "."
      ), paste0(
        design, "4 subjects, 4 trials, 5 simulated data sets, 2 chains, ",
        "500 iterations, seed ", seeds[["sbc"]], "."
      )
    )
    if (!second) {
      swap <- present
      present <- absent
      absent <- swap
    }
    for (sentence in present) {
      expect_match(text, sentence, fixed = TRUE, info = cases$tz[[i]])
    }
    for (sentence in absent) {
      expect_no_match(text, sentence, fixed = TRUE, info = cases$tz[[i]])
    }
  }
})

test_that("the card says of a setting that is a function only that it is one", {
  skip_card_render()
  plan <- small_validation_plan(
    sampler = list(init = function() 0, nested = list(f = function() 1))
  )
  dir <- withr::local_tempdir()
  result <- mock_validation(plan, dir, validation_mock_fitter())
  # judged by another version, without the run's headline: none is guessed
  result$judged_by <- "9.9.9"
  out <- file.path(dir, "card.html")
  render_card(result, out)
  text <- card_visible_text(out)
  expect_no_match(text, "When it was run", fixed = TRUE)
  expect_match(text, "init a function;", fixed = TRUE)
  expect_match(text, "nested f = a function ", fixed = TRUE)
  # the share the plan leaves open is the judging version's
  expect_match(text, "it is the default of bmmtools 9.9.9.", fixed = TRUE)
})
