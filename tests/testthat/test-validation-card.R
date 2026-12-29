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

# One stage's section of a card's text: from the title's last occurrence (the
# contents and the verdicts table come first) to the next stage's
card_section <- function(text, title, next_title) {
  pieces <- strsplit(text, title, fixed = TRUE)[[1L]]
  strsplit(pieces[[length(pieces)]], next_title, fixed = TRUE)[[1L]][[1L]]
}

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

test_that("every stage has a section, run or not", {
  skip_card_render()
  card <- rendered()
  for (title in card$result$stages$title) {
    expect_match(card$text, title, fixed = TRUE)
  }
  # in the stage's own section, not only in the verdicts' notes
  expect_match(card$text, "not built\\s*:\\s*not run \\(#6\\)")
  expect_match(
    card$text,
    "not applicable\\s*:\\s*the grid has no design with 50 subjects"
  )
  expect_match(
    card$text, "not applicable\\s*:\\s*no reference implementation"
  )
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

test_that("the guidance section prints each purpose and labels the median r", {
  skip_card_render()
  # the read-off plan's generator gives the subjects a spread, so the mock's
  # subject estimates have an r to label
  dir <- withr::local_tempdir()
  result <- mock_validation(
    readoff_validation_plan(), dir, validation_mock_fitter()
  )
  # median r set by hand at and around the cut points, each with the string
  # the card must print: three digits, or as many as keep the label
  shown <- c(
    "0.7998 (limited)", "0.8996 (adequate)", "0.85 (adequate)", "0.95 (good)"
  )
  at <- which(result$numbers$metric == "r_median")
  expect_true(length(at) >= length(shown))
  values <- c(0.79985, 0.8996, 0.85, 0.95)
  result$numbers$value[at] <- rep_len(values, length(at))
  result$guidance <- card_guidance(result)
  out <- file.path(dir, "card.html")
  render_card(result, out)
  card <- list(result = result, out = out, text = card_visible_text(out))
  guidance <- result$guidance
  section <- card_section(card$text, "What each design supports", "Changes")
  headings <- c(
    "population means" = "Population means: interval width",
    "correlations" = "Correlations between parameters",
    "subject estimates" = "Subject estimates: median r",
    "sampling" = "Sampling: fits with problems"
  )
  expect_setequal(unique(guidance$purpose), names(headings))
  for (heading in headings) expect_match(section, heading, fixed = TRUE)
  for (string in shown) {
    expect_match(section, string, fixed = TRUE, info = string)
  }
  expect_no_match(section, "0.8 (limited)", fixed = TRUE)
  expect_no_match(section, "0.9 (adequate)", fixed = TRUE)
  # the SDs the labels hold for, as the plan simulates them
  sds <- card$result$plan$sds
  expect_match(
    section,
    paste(names(sds), format(signif(sds, 3), trim = TRUE), collapse = ", "),
    fixed = TRUE
  )
  for (word in c("not met", "not judged", "validated")) {
    expect_no_match(section, word, fixed = TRUE)
  }
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("a result stored without guidance renders without its section", {
  skip_card_render()
  dir <- withr::local_tempdir()
  result <- card_result(dir)
  result$guidance <- NULL
  out <- file.path(dir, "card.html")
  render_card(result, out)
  text <- card_visible_text(out)
  expect_no_match(text, "What each design supports", fixed = TRUE)
  expect_match(text, "Mixture weights", fixed = TRUE)
})

test_that("a model section prints its title and its numbers", {
  skip_card_render()
  card <- rendered()
  expect_match(card$text, "Mixture weights", fixed = TRUE)
})

test_that("the calibration's section prints the entry's prior and its scope", {
  skip_card_render()
  card <- rendered()
  plan <- card$result$plan
  # the small plan keeps the mixture2p entry's prior and reason
  expect_false(is.null(plan$sbc$prior))
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  for (row in plan$sbc$prior$prior) {
    expect_match(section, row, fixed = TRUE)
    # listed once: the prior check points here instead of repeating them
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
    section, "the recovery stage fits under bmm's default priors",
    fixed = TRUE
  )
  # the prior check is judged under the same prior, and says so
  pp <- card_section(card$text, "Prior predictive", "Implementation (SBC)")
  expect_match(
    pp, "judged on the draws under the calibration's prior",
    fixed = TRUE
  )
})

test_that("a calibration under bmm's defaults says so in both sections", {
  skip_card_render()
  card <- render_prior_card(list(prior = NULL))
  expect_null(card$result$plan$sbc$prior)
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_match(
    section, "The calibration's prior: bmm's default priors.",
    fixed = TRUE
  )
  # the entry's reason goes with its prior
  expect_no_match(section, "overflows", fixed = TRUE)
  expect_no_match(section, "No reason was given", fixed = TRUE)
  expect_match(
    section, "the recovery stage fits under bmm's default priors",
    fixed = TRUE
  )
  pp <- card_section(card$text, "Prior predictive", "Implementation (SBC)")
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
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_match(section, "normal(1.5, 0.4)", fixed = TRUE)
  expect_match(section, "No reason was given for this prior.", fixed = TRUE)
  expect_no_match(section, "overflows", fixed = TRUE)
  expect_no_match(section, "prior: bmm's default priors", fixed = TRUE)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

# The rendered card's result changed by `change`, rendered again
rerender <- function(change, envir = parent.frame()) {
  result <- change(rendered()$result)
  out <- file.path(withr::local_tempdir(.local_envir = envir), "card.html")
  render_card(result, out)
  list(result = result, out = out, text = card_visible_text(out))
}

test_that("a prior on dpars names the parameter of each row", {
  # the ezdm prior has three SD rows that differ only in their dpar
  skip_card_render()
  prior <- validation_defaults("ezdm")$sbc$prior
  card <- rerender(function(result) {
    result$plan$sbc$prior <- prior
    result
  })
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_match(section, "prior class dpar", fixed = TRUE)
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
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_match(section, "nlpar lb", fixed = TRUE)
  expect_match(
    section, "normal(1.5, 0.4) b Intercept kappa 0.1",
    fixed = TRUE
  )
  # brms' bookkeeping columns are not the prior
  expect_no_match(section, "source", fixed = TRUE)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("a prior without coef, dpar or nlpar columns prints", {
  skip_card_render()
  card <- rerender(function(result) {
    result$plan$sbc$prior <- data.frame(prior = "normal(0, 0.3)", class = "sd")
    result
  })
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_match(section, "prior class normal(0, 0.3) sd", fixed = TRUE)
  expect_no_match(section, "coef", fixed = TRUE)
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
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_match(section, "stale", fixed = TRUE)
  expect_match(section, "may not be the one it ran under", fixed = TRUE)
  expect_match(section, "The current plan's prior:", fixed = TRUE)
  expect_no_match(section, "The calibration's prior:", fixed = TRUE)
  for (row in card$result$plan$sbc$prior$prior) {
    expect_match(section, row, fixed = TRUE)
  }
  # the design is the current plan's too
  designs <- c(
    "3 subjects, 4 trials, 8 draws, " = card_section(
      card$text, "Prior predictive", "Implementation (SBC)"
    ),
    "4 subjects, 4 trials, 5 simulated data sets, " = section
  )
  for (design in names(designs)) {
    expect_match(
      designs[[design]],
      paste0("The current plan's design and sampler for this check: ", design),
      fixed = TRUE, info = design
    )
  }
})

test_that("an excluded calibration's prior is listed by the prior check", {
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
  section <- card_section(text, "Implementation (SBC)", "Recovery")
  expect_match(section, "excluded", fixed = TRUE)
  expect_no_match(section, "prior:", fixed = TRUE)
  expect_no_match(section, "A calibration speaks for", fixed = TRUE)
  expect_no_match(section, "design and sampler", fixed = TRUE)
  expect_no_match(section, plan$sbc$prior$prior[[1L]], fixed = TRUE)
  # the prior check drew and was judged under that prior, so its section
  # lists the rows and the reason, and points nowhere else
  pp <- card_section(text, "Prior predictive", "Implementation (SBC)")
  expect_match(
    pp, "judged on the draws under the calibration's prior",
    fixed = TRUE
  )
  expect_no_match(pp, "listed in", fixed = TRUE)
  expect_match(pp, "The calibration's prior:", fixed = TRUE)
  expect_match(pp, plan$sbc$prior_reason, fixed = TRUE)
  for (row in plan$sbc$prior$prior) {
    expect_match(pp, row, fixed = TRUE)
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
    section <- card_section(card$text, "Implementation (SBC)", "Recovery")
    expect_match(section, status, fixed = TRUE)
    expect_match(section, "The calibration's prior:", fixed = TRUE)
    for (row in card$result$plan$sbc$prior$prior) {
      expect_match(section, row, fixed = TRUE)
    }
    expect_match(section, "A calibration speaks for", fixed = TRUE)
    designs <- c(
      "3 subjects, 4 trials, 8 draws, " = card_section(
        card$text, "Prior predictive", "Implementation (SBC)"
      ),
      "4 subjects, 4 trials, 5 simulated data sets, " = section
    )
    for (design in names(designs)) {
      expect_match(
        designs[[design]],
        paste0("The plan's design and sampler for this check: ", design),
        fixed = TRUE, info = paste(status, design)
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
    result$verdicts$note[at] <- "not judged: no floor or ceiling is known"
    result
  })
  pp <- card_section(card$text, "Prior predictive", "Implementation (SBC)")
  expect_no_match(pp, "judged on the draws under", fixed = TRUE)
  expect_match(pp, "The draws were not judged", fixed = TRUE)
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
  expect_match(text, "No earlier result was given", fixed = TRUE)
  expect_identical(
    card_unexplained_numbers(out, readRDS(file.path(dir, "result.rds"))),
    character()
  )
})

test_that("the data requirements section prints the read-off and its bar", {
  skip_card_render()
  dir <- withr::local_tempdir()
  result <- mock_validation(
    readoff_validation_plan(), dir, validation_mock_fitter()
  )
  out <- file.path(dir, "card.html")
  render_card(result, out)
  text <- card_visible_text(out)
  # the title's last occurrence is the section's heading (the contents
  # and the verdicts table come first); the next stage ends it
  pieces <- strsplit(text, "Data requirements", fixed = TRUE)[[1L]]
  section <- sub(" Agreement .*", "", pieces[[length(pieces)]])
  expect_lt(nchar(section), nchar(text) / 2)
  # the bar is stated as a convention in the section itself
  expect_match(
    section, "The read-off at r_low 0.8 is a convention, not a finding",
    fixed = TRUE
  )
  expect_match(section, "n_trials_at_r_low_0.7", fixed = TRUE)
  expect_match(section, "n_trials_at_r_low_0.9", fixed = TRUE)
  # the all-terms row: 10, 20 and 40 trials
  expect_match(section, "8 subjects\\s+subject\\s+all\\s+10\\s+20\\s+40")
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
  text <- card_visible_text(out)
  pieces <- strsplit(text, "Data requirements", fixed = TRUE)[[1L]]
  section <- sub(" Agreement .*", "", pieces[[length(pieces)]])
  expect_match(section, "n_trials_at_r_low_0.95", fixed = TRUE)
  expect_match(section, "subject\\s+all\\s+10\\s+40\\s+\u2013")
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

test_that("the calibration's section prints the rule, its reason and the counts", {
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
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_match(section, "The first data set is refused.", fixed = TRUE)
  # the rule is printed as highlighted code, whose tokens the visible
  # text separates with spaces
  expect_match(gsub(" ", "", section), "seen<<-TRUE", fixed = TRUE)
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
  section <- card_section(card$text, "Implementation (SBC)", "Recovery")
  expect_no_match(section, "refused", fixed = TRUE)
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
  section <- card_section(card$text, "Posterior checks", "Model sections")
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
      "priorsense flags b_kappa_Intercept at 5 x 10",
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
  text <- card_visible_text(out)
  section <- card_section(text, "Posterior checks", "Changes")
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
      "priorsense gives no sensitivity at 6 x 20; the note column of the",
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
  section <- card_section(card_visible_text(out), "Posterior checks", "Changes")
  expect_match(
    section,
    paste(
      "The checks read one stored fit at each of 5 x 10; the other designs",
      "have no stored fit, and nothing is judged."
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
  result$run_headline <- result$headline
  cases <- list(
    absent = list(judged_by = NULL, shown = FALSE),
    same = list(judged_by = run, shown = FALSE),
    other = list(judged_by = "99.0.0", shown = TRUE)
  )
  for (case in names(cases)) {
    judged <- result
    judged["judged_by"] <- list(cases[[case]]$judged_by)
    out <- file.path(dir, paste0(case, ".html"))
    render_card(judged, out)
    text <- card_visible_text(out)
    section <- card_section(text, "Run and plan", "Verdicts")
    expect_identical(
      grepl("Judged by bmmtools 99.0.0", section, fixed = TRUE),
      cases[[case]]$shown,
      info = case
    )
    expect_identical(
      grepl("Judged by", text, fixed = TRUE), cases[[case]]$shown,
      info = case
    )
    expect_identical(
      grepl("When it was run", text, fixed = TRUE), cases[[case]]$shown,
      info = case
    )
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
  expect_match(text, "What each design supports", fixed = TRUE)
  # the three stages that do not gate the headline unless a plan says so
  ungated <- c("prior_predictive", "identifiability", "data_requirements")
  stages <- result$stages
  titles <- stages$title[stages$stage %in% ungated]
  expect_match(
    text,
    paste0(
      "Reported without gating the headline, by default: ",
      paste(titles, collapse = ", "), "."
    ),
    fixed = TRUE
  )
  expect_identical(card_unexplained_numbers(out, result), character())
})

# the benchmark

# A number as the card prints it: three significant digits
card_printed <- function(x) format(signif(x, 3), trim = TRUE)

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

  expect_match(text, "Computation .* Performance .* Identifiability")
  section <- card_section(text, "Performance", "Identifiability")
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
  expect_match(section, "speed-up over one thread", fixed = TRUE)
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
  section <- card_section(
    card_visible_text(out), "Performance", "Identifiability"
  )
  expect_match(
    section, "(2000 data rows) with one implementation.", fixed = TRUE
  )
  expect_no_match(section, "speed-up", fixed = TRUE)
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
  section <- card_section(
    card_visible_text(out), "Performance", "Identifiability"
  )
  expect_match(section, "3 of 5 runs; 1 run failed", fixed = TRUE)
  # no implementation has a speed-up, so the column is not shown
  expect_match(
    section, "current:2 2 – – – – 0 of 2 runs; 2 runs failed",
    fixed = TRUE
  )
  expect_no_match(section, "speed-up", fixed = TRUE)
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
  section <- card_section(
    card_visible_text(out), "Performance", "Identifiability"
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
  expect_no_match(section, "speed-up", fixed = TRUE)
  expect_identical(
    card_unexplained_numbers(out, card$result, record), character()
  )
})

test_that("without a benchmark the card has no Performance section", {
  skip_card_render()
  card <- rendered()
  expect_no_match(card$text, "Performance", fixed = TRUE)
  # the template without the section's code renders the same bytes: the
  # section's code prints nothing when no record is given
  lines <- readLines(system.file("card", "card.qmd", package = "bmmtools"))
  param <- grep("^  benchmark: \"\"$", lines)
  first <- grep("^# the benchmark passed beside the result", lines)
  loop <- grep("^for \\(i in seq_len\\(nrow\\(stages\\)\\)\\) \\{$", lines)
  calls <- grep(
    "if (identical(stage, \"computation\")) performance_section()",
    lines,
    fixed = TRUE
  )
  expect_length(param, 1L)
  expect_length(first, 1L)
  expect_length(loop, 1L)
  expect_length(calls, 2L)
  template <- withr::local_tempfile(fileext = ".qmd")
  writeLines(lines[-c(param, seq(first, loop - 1L), calls)], template)
  out <- file.path(withr::local_tempdir(), "without.html")
  render_card(file.path(card$dir, "result.rds"), out, template = template)
  bytes <- function(file) readBin(file, "raw", file.size(file))
  expect_identical(bytes(out), bytes(card$out))
})

test_that("the Performance section reads only fields the check requires", {
  # the template cannot call bmmtools, so it names the record's fields
  # itself; a record that passes the check must hold every one of them
  lines <- readLines(system.file("card", "card.qmd", package = "bmmtools"))
  first <- grep("^# the benchmark passed beside the result", lines)
  loop <- grep("^for \\(i in seq_len\\(nrow\\(stages\\)\\)\\) \\{$", lines)
  code <- paste(lines[first:(loop - 1L)], collapse = "\n")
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

# The execute_params render_card() hands to Quarto, with Quarto itself
# replaced by a function that records them and the first bytes of each
# figure file beside the template, and writes an empty card. Needs the
# quarto package for the binding, not the CLI.
card_params_given <- function(result, ...) {
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(quarto_cli_path = function() "quarto")
  local_mocked_bindings(
    quarto_render = function(input, execute_params, ...) {
      seen$params <- execute_params
      files <- unlist(execute_params$figures$files)
      paths <- file.path(dirname(input), files)
      seen$heads <- lapply(paths[file.exists(paths)], readBin,
        what = "raw", n = 8L
      )
      file.create(file.path(dirname(input), "card.html"))
    },
    .package = "quarto"
  )
  render_card(result, withr::local_tempfile(fileext = ".html"), ...)
  seen
}

card_with_recovery <- function() {
  structure(list(recovery = "a recovery"), class = "bmmtools_validation")
}

# A template of one's own, with the given lines in its params block
card_own_template <- function(params) {
  file <- withr::local_tempfile(fileext = ".qmd", .local_envir = parent.frame())
  writeLines(
    c(
      "---", "title: Own card", "params:", params, "---", "",
      "```{r}", "cat(\"own\")", "```"
    ),
    file
  )
  file
}

test_that("the template receives the files the figure step wrote", {
  skip_if_not_installed("quarto")
  local_mocked_bindings(ggplot2_installed = function() TRUE)
  # the step's return is the contract: one file per figure it drew
  drawn <- list(
    three = c(population = "a.png", subject = "b.png", convergence = "c.png"),
    two = c(population = "a.png", convergence = "c.png")
  )
  for (case in names(drawn)) {
    local_mocked_bindings(draw_card_figures = function(result, dir) {
      drawn[[case]]
    })
    params <- card_params_given(card_with_recovery())$params
    expect_identical(
      names(params$figures$files), names(drawn[[case]]),
      info = case
    )
    expect_identical(params$figures$needs, "", info = case)
  }
})

test_that("the figure step gets a directory that render_card removes", {
  skip_if_not_installed("quarto")
  dir <- NULL
  local_mocked_bindings(
    ggplot2_installed = function() TRUE,
    draw_card_figures = function(result, dir) {
      dir <<- dir
      expect_true(dir.exists(dir))
      character()
    }
  )
  card_params_given(card_with_recovery())
  expect_false(dir.exists(dir))
})

test_that("without ggplot2 the template is told which package is missing", {
  skip_if_not_installed("quarto")
  local_mocked_bindings(
    ggplot2_installed = function() FALSE,
    draw_card_figures = function(result, dir) stop("must not be called")
  )
  params <- card_params_given(card_with_recovery())$params
  expect_identical(params$figures$needs, "ggplot2")
  expect_length(params$figures$files, 0L)
})

test_that("a failing figure step warns once and the card has no figures", {
  skip_if_not_installed("quarto")
  local_mocked_bindings(
    ggplot2_installed = function() TRUE,
    draw_card_figures = function(result, dir) stop("the device is gone")
  )
  warnings <- list()
  params <- withCallingHandlers(
    card_params_given(card_with_recovery())$params,
    warning = function(w) {
      warnings[[length(warnings) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1L)
  expect_match(conditionMessage(warnings[[1L]]), "the device is gone")
  expect_match(conditionMessage(warnings[[1L]]), "without them")
  expect_false("figures" %in% names(params))
})

test_that("a result without a recovery stage has no figures and no sentence", {
  skip_if_not_installed("quarto")
  local_mocked_bindings(
    ggplot2_installed = function() FALSE,
    draw_card_figures = function(result, dir) stop("must not be called")
  )
  result <- structure(list(), class = "bmmtools_validation")
  params <- card_params_given(result)$params
  expect_false("figures" %in% names(params))
})

test_that("a template that does not declare figures is not given them", {
  skip_if_not_installed("quarto")
  skip_if_not_installed("knitr")
  step <- 0L
  local_mocked_bindings(
    draw_card_figures = function(result, dir) {
      step <<- step + 1L
      stop("must not be called")
    }
  )
  templates <- list(
    result_only = card_own_template("  result: ''"),
    similar_name = card_own_template(c("  result: ''", "  figures_x: ''"))
  )
  for (installed in c(TRUE, FALSE)) {
    local_mocked_bindings(ggplot2_installed = function() installed)
    for (case in names(templates)) {
      info <- paste(case, installed)
      warnings <- list()
      params <- withCallingHandlers(
        card_params_given(
          card_with_recovery(),
          template = templates[[case]]
        )$params,
        warning = function(w) {
          warnings[[length(warnings) + 1L]] <<- w
          invokeRestart("muffleWarning")
        }
      )
      expect_identical(length(warnings), 0L, info = info)
      expect_false("figures" %in% names(params), info = info)
    }
  }
  expect_identical(step, 0L)
})

test_that("a template that declares figures, in either form, is given them", {
  skip_if_not_installed("quarto")
  skip_if_not_installed("knitr")
  local_mocked_bindings(
    ggplot2_installed = function() TRUE,
    draw_card_figures = function(result, dir) c(population = "a.png")
  )
  templates <- list(
    short = card_own_template(c("  result: ''", "  figures: ''")),
    long = card_own_template(
      c("  result: ''", "  figures:", "    value: ''")
    )
  )
  for (case in names(templates)) {
    params <- card_params_given(
      card_with_recovery(),
      template = templates[[case]]
    )$params
    expect_identical(names(params$figures$files), "population", info = case)
  }
})

test_that("the figures are PNG files beside the template, drawn quietly", {
  skip_validation_run()
  skip_if_not_installed("quarto")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("knitr")
  signature <- as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))
  # a plan whose parameters do not vary between subjects has no subject level
  plans <- list(
    varying = small_validation_plan(),
    fixed = small_validation_plan(sds = c(kappa = 0, thetat = 0))
  )
  expected <- list(
    varying = c("population", "subject", "convergence"),
    fixed = c("population", "convergence")
  )
  for (case in names(plans)) {
    result <- mock_validation(
      plans[[case]], withr::local_tempdir(), validation_mock_fitter()
    )
    # the mock grid draws lines of one point, about which ggplot2 sends
    # messages while it renders
    seen <- NULL
    messages <- list()
    seen <- withCallingHandlers(
      card_params_given(result),
      message = function(m) {
        messages[[length(messages) + 1L]] <<- m
        invokeRestart("muffleMessage")
      }
    )
    expect_identical(length(messages), 0L, info = case)
    expect_identical(
      names(seen$params$figures$files), expected[[case]],
      info = case
    )
    expect_identical(
      length(seen$heads), length(expected[[case]]),
      info = case
    )
    expect_true(
      all(vapply(seen$heads, identical, logical(1), signature)),
      info = case
    )
  }
})

test_that("the card shows its figures, with alt text that carries no number", {
  skip_card_render()
  skip_if_not_installed("ggplot2")
  card <- rendered()
  images <- regmatches(card$html, gregexpr("<img [^>]*>", card$html))[[1L]]
  expect_length(images, 3L)
  expect_true(all(grepl(" alt=\"[^\"]+\"", images)))
  alt <- sub(".* alt=\"([^\"]*)\".*", "\\1", images)
  expect_false(any(grepl("[0-9]", alt)))
  # the images are inside the file, which stands alone
  expect_true(all(grepl("src=\"data:image/png;base64,", images, fixed = TRUE)))
  # the profiles sit in the recovery section, the tile in the computation's
  parts <- strsplit(card$html, "<h[1-6][ >]")[[1L]]
  images_in <- function(stage) {
    title <- card$result$stages$title[card$result$stages$stage == stage]
    part <- parts[startsWith(sub("^[^>]*>", "", parts), title)]
    lengths(regmatches(part, gregexpr("<img ", part, fixed = TRUE)))
  }
  expect_identical(images_in("recovery"), 2L)
  expect_identical(images_in("computation"), 1L)
  expect_identical(card_unexplained_numbers(card$out, card$result), character())
})

test_that("a card written to a directory is the only file there", {
  skip_card_render()
  card <- rendered()
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(file.path(card$dir, "result.rds"), out)
  expect_identical(list.files(dirname(out)), "card.html")
})

test_that("a template of your own without figures renders without them", {
  skip_card_render()
  card <- rendered()
  template <- card_own_template("  result: ''")
  out <- file.path(withr::local_tempdir(), "own.html")
  render_card(file.path(card$dir, "result.rds"), out, template = template)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "own", fixed = TRUE)
  expect_no_match(html, "<img ", fixed = TRUE)
})

test_that("a card rendered without ggplot2 says so in place of the figures", {
  skip_card_render()
  card <- rendered()
  local_mocked_bindings(ggplot2_installed = function() FALSE)
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(file.path(card$dir, "result.rds"), out)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("<img ", html, fixed = TRUE))
  text <- card_visible_text(out)
  sentence <- gregexpr("which is not installed", text, fixed = TRUE)[[1L]]
  expect_length(sentence, 1L)
  expect_match(text, "need the ggplot2 package", fixed = TRUE)
  expect_identical(card_unexplained_numbers(out, card$result), character())
})

test_that("a card whose figures could not be drawn has none and no sentence", {
  skip_card_render()
  card <- rendered()
  local_mocked_bindings(draw_card_figures = function(result, dir) character())
  out <- file.path(withr::local_tempdir(), "card.html")
  render_card(file.path(card$dir, "result.rds"), out)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("<img ", html, fixed = TRUE))
  expect_no_match(card_visible_text(out), "ggplot2", fixed = TRUE)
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
  # the cell: replication 1 of the 6 x 20 design (6 subjects, 20 trials)
  expect_match(
    text,
    "replication 1 of the 6 x 20 design (6 subjects, 20 trials)",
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
  shown <- NULL
  local_mocked_bindings(quarto_cli_path = function() "quarto")
  local_mocked_bindings(
    quarto_render = function(input, execute_params, ...) {
      shown <<- readRDS(execute_params$result)
      file.create(file.path(dirname(input), "card.html"))
    },
    .package = "quarto"
  )
  render_card(file, withr::local_tempfile(fileext = ".html"))
  expect_identical(tools::md5sum(file), stored)

  fields <- names(reference_without_paths)
  for (field in fields) {
    expect_identical(
      unique(shown$plan$reference[[field]]), reference_without_paths[[field]],
      info = field
    )
  }
  # the five fields are all that is replaced
  shown$plan$reference[fields] <- given$plan$reference[fields]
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
  why <- "not run : the run by bmmtools 0.2.0 had no such stage"
  sections <- list(
    card_section(text, "Identifiability", "Individual differences"),
    card_section(text, "Posterior checks", "What each design supports")
  )
  for (section in sections) {
    expect_match(section, gsub(" ", " *", why))
    expect_no_match(section, "Reported without gating", fixed = TRUE)
  }
  # the lists of what gates name only stages that the run had
  expect_match(
    text, "without gating the headline, by default: Prior predictive.",
    fixed = TRUE
  )
  expect_no_match(text, "Gating the headline although", fixed = TRUE)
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
    iterations = "iter 100000 ",
    "sampler setting" = "adapt_delta 0.9995 ",
    "nested sampler setting" = "control max_treedepth = 100000 ",
    "unnamed list" = "stages 2, 3 ",
    "empty list" = paste0("extra ", "\u2013", " "),
    "partly named list" = "mixed a = 1, 2 ",
    "large number that is not whole" = " 200000 ",
    "small number" = " 1.23e-07 ",
    "grid's owner" = paste(
      "The plan's recovery grid, each design 2 times under the seed 2603:"
    ),
    "sampler's owner" = "The plan's sampler settings for the recovery fits:",
    "tolerance note" = "the criterion allows up to 0.05",
    "whole number" = " 123456 ",
    "rounded estimate" = " 0.123 ",
    started = "Started 2026-01-01 12:00:00 UTC "
  )
  resumed_sentence <- paste(
    "The run was resumed: Started and Seconds are those of its last call.",
    "The time of a stage below is that of the call that finished it,",
    "without fits read from an earlier call."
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
  expect_match(text, "init a function ", fixed = TRUE)
  expect_match(text, "nested f = a function ", fixed = TRUE)
  # the share the plan leaves open is the judging version's
  expect_match(text, "it is the default of bmmtools 9.9.9.", fixed = TRUE)
})
