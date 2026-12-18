# write_explorer_data(): the data of the cell explorer. Inputs are the shipped
# recovery_mixture2p, the hand-built grid of helper-plot-design.R and a mock
# validation run. Expected values come from the input rows, from the plot
# object's built layers, or by hand; numbers are written at 4 significant
# digits, so they are compared at a relative 5e-4.

explorer_of <- function(x, ...) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- file.path(dir, "e.json")
  write_explorer_data(x, path, ...)
  list(path = path, json = jsonlite::read_json(path, simplifyVector = FALSE))
}

# A table written by column as a data frame, null as NA
explorer_table <- function(block) {
  columns <- lapply(block, function(values) {
    simple <- lapply(values, function(v) v %||% NA)
    unlist(simple)
  })
  as.data.frame(columns, stringsAsFactors = FALSE)
}

test_that("the file has the schema's keys, in order, with their types", {
  skip_if_not_installed("jsonlite")
  json <- explorer_of(recovery_mixture2p, model = "mixture2p")$json

  expect_named(json, c(
    "schema_version", "model", "bmm_version", "bmm_ref", "bmmtools_version",
    "generated", "written_by", "design", "terms", "ci_level", "summary",
    "profiles", "fits", "correlations", "cells", "run_record"
  ))
  expect_identical(json$schema_version, "1")
  expect_identical(json$model, "mixture2p")
  # the shipped grid carries no run record
  expect_null(json$bmm_version)
  expect_identical(json$run_record, list())
  expect_identical(json$generated, format(Sys.Date()))
  expect_identical(
    json$written_by, as.character(utils::packageVersion("bmmtools"))
  )
  expect_identical(unlist(json$design$columns), c("n_subjects", "n_trials"))
  expect_named(json$design$rows, c("condition", "n_subjects", "n_trials"))
  expect_named(json$terms, unique(recovery_mixture2p$level))
  expect_identical(json$ci_level, 0.95)
  expect_named(json$profiles, c(
    "level", "n_subjects", "n_trials", "term", "metric", "value", "lower",
    "upper"
  ))
  expect_named(json$fits, c(
    "condition", "replication", "level", "term", "id", "true_value",
    "estimate", "ci_low", "ci_high", "covered"
  ))
  expect_length(json$fits$estimate, nrow(recovery_mixture2p))
  expect_null(json$correlations)
  expect_named(json$cells, c(
    "condition", "replication", "converged", "failed", "fit_seconds"
  ))
  expect_false("ci_level" %in% names(json$summary))
  expect_length(json$summary$term, nrow(summary(recovery_mixture2p)))
})

test_that("the fits are the grid's rows; the cells keep no file or seed", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  cells <- attr(x, "cells")
  cells$seed <- seq_len(nrow(cells))
  cells$file <- file.path("fits", paste0(cells$condition, ".rds"))
  attr(x, "cells") <- cells
  json <- explorer_of(x)$json

  fits <- explorer_table(json$fits)
  expect_identical(nrow(fits), nrow(x))
  for (column in c("condition", "level", "term", "id", "covered")) {
    expect_identical(fits[[column]], unname(x[[column]]), info = column)
  }
  expect_equal(fits$replication, x$replication)
  for (column in c("true_value", "estimate", "ci_low", "ci_high")) {
    expect_equal(
      fits[[column]], unname(x[[column]]),
      tolerance = 5e-4, info = column
    )
  }

  expect_named(json$cells, c(
    "condition", "replication", "converged", "failed", "fit_seconds"
  ))
  written <- explorer_table(json$cells)
  expect_identical(written$converged, cells$converged)
  expect_identical(written$failed, cells$failed)

  cors <- explorer_table(json$correlations)
  expect_equal(
    cors$estimate, attr(x, "correlations")$estimate,
    tolerance = 5e-4
  )
  expect_identical(unlist(json$terms$correlation), "a__b")
})

test_that("the profiles hold the points and bars plot_design() draws", {
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("ggplot2")
  x <- design_fixture()
  profiles <- explorer_table(explorer_of(x)$json$profiles)
  trials <- sort(unique(attr(x, "grid")$n_trials))
  subjects <- sort(unique(attr(x, "grid")$n_subjects))

  # the built layers locate a point by its panel (metric, term), its colour
  # group (subjects, in increasing order) and its dodged x (log trials)
  layer_rows <- function(p, geom) {
    d <- design_layer(p, geom)
    near <- vapply(d$x, function(v) which.min(abs(log10(trials) - v)), 1L)
    data.frame(
      metric = as.character(d$metric),
      term = if ("term" %in% names(d)) as.character(d$term) else NA,
      n_subjects = subjects[d$group], n_trials = trials[near],
      y = d$y %||% NA, ymin = d$ymin %||% NA, ymax = d$ymax %||% NA
    )
  }
  checked <- 0L
  for (level in c("population", "sd", "subject", "correlation", "cells")) {
    mine <- profiles[profiles$level == level, ]
    p <- if (level == "cells") {
      plot_design(x, metric = c("pass_rate", "fit_seconds"))
    } else {
      plot_design(x, level = level)
    }
    points <- layer_rows(p, "GeomPoint")
    bars <- layer_rows(p, "GeomLinerange")
    for (i in seq_len(nrow(mine))) {
      row <- mine[i, ]
      at <- function(d) {
        d$metric == row$metric & d$n_subjects == row$n_subjects &
          d$n_trials == row$n_trials & (is.na(row$term) | d$term %in% row$term)
      }
      info <- paste(level, row$metric, row$term, row$n_subjects, row$n_trials)
      expect_equal(
        row$value, points$y[at(points)],
        tolerance = 5e-4, info = info
      )
      if (is.na(row$lower)) {
        # a metric without a bar draws no line range there
        expect_false(any(at(bars)), info = info)
      } else {
        expect_equal(
          c(row$lower, row$upper), c(bars$ymin[at(bars)], bars$ymax[at(bars)]),
          tolerance = 5e-4, info = info
        )
      }
      checked <- checked + 1L
    }
  }
  # four designs: 2 terms x 4 metrics for population means and SDs, 2 x 3
  # for subjects, one pair x 4 for correlations, 2 cell metrics
  expect_identical(checked, 4L * (8L + 8L + 6L + 4L + 2L))

  # the population coverage bar is a 95 % Wilson interval of the
  # replications that covered
  pop <- tibble::as_tibble(x)[x$level == "population", ]
  grid <- attr(x, "grid")
  for (i in seq_len(nrow(grid))) {
    for (term in c("a", "b")) {
      d <- pop[pop$condition == sprintf("row-%d", i) & pop$term == term, ]
      row <- profiles[
        profiles$level == "population" & profiles$metric == "coverage" &
          profiles$term == term & profiles$n_subjects == grid$n_subjects[[i]] &
          profiles$n_trials == grid$n_trials[[i]],
      ]
      expect_equal(
        c(row$lower, row$upper), wilson_by_hand(sum(d$covered), nrow(d)),
        tolerance = 5e-4, info = paste(i, term)
      )
    }
  }
})

test_that("the written bytes name no path, user, machine or unlisted column", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  run_dir <- withr::local_tempdir()
  cells <- attr(x, "cells")
  cells$file <- file.path(run_dir, paste0(cells$condition, ".rds"))
  attr(x, "cells") <- cells
  info <- data.frame(
    when = c("start", "end"), bmm_version = "1.4.2", bmmtools_version = "0.3.1",
    hostname = Sys.info()[["nodename"]], process_mark = "mark-8812",
    secret = "classified"
  )
  out <- explorer_of(x, run_info = info)

  expect_no_local_bytes(
    out$path,
    extra = c(run_dir, normalizePath(run_dir), "classified", "mark-8812")
  )
  for (row in out$json$run_record) {
    expect_false(any(c("hostname", "process_mark", "secret") %in% names(row)))
    expect_true(all(c("when", "bmm_version") %in% names(row)))
  }
})

test_that("an array of one element stays an array", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  rows <- tibble::as_tibble(x)
  rows <- rows[rows$condition == "row-1" & rows$term == "a", ]
  y <- new_bmmtools_recovery(rows, scale = "link", ci_level = 0.95)
  cells <- attr(x, "cells")
  attr(y, "cells") <- cells[cells$condition == "row-1", ]
  attr(y, "grid") <- attr(x, "grid")[1L, , drop = FALSE]
  attr(y, "correlations") <- NULL
  json <- explorer_of(y)$json

  expect_identical(json$design$rows$n_subjects, list(10L))
  expect_identical(json$design$rows$condition, list("row-1"))
  expect_identical(json$terms$population, list("a"))
  expect_identical(json$design$columns, list("n_subjects", "n_trials"))
  expect_null(json$correlations)
})

test_that("the arguments are checked before anything is written", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  path <- file.path(withr::local_tempdir(), "e.json")
  no_grid <- x
  attr(no_grid, "grid") <- NULL
  cases <- list(
    list(call = quote(write_explorer_data(list(), path)), arg = "x"),
    list(call = quote(write_explorer_data(no_grid, path)), arg = "x"),
    list(call = quote(write_explorer_data(x, "e.txt")), arg = "path"),
    list(call = quote(write_explorer_data(x, c(path, path))), arg = "path"),
    list(
      call = quote(write_explorer_data(x, path, run_info = "a")),
      arg = "run_info"
    ),
    list(call = quote(write_explorer_data(x, path, model = 1)), arg = "model")
  )
  for (case in cases) {
    expect_error(
      eval(case$call), paste0("`", case$arg, "`"),
      fixed = TRUE, info = deparse(case$call)
    )
  }
  expect_false(file.exists(path))

  # the two writers check `path` with the same words
  validation <- structure(list(), class = "bmmtools_validation")
  for (bad in list("e.txt", c(path, path), NA_character_)) {
    expect_identical(
      tryCatch(write_explorer_data(x, bad), error = conditionMessage),
      tryCatch(write_card_summary(validation, bad), error = conditionMessage),
      info = paste(bad, collapse = ", ")
    )
  }

  local_mocked_bindings(
    check_installed = function(pkg, reason = NULL, ...) {
      cli::cli_abort("The package \"{pkg}\" is required {reason}")
    },
    .package = "rlang"
  )
  expect_error(
    write_explorer_data(x, path),
    "\"jsonlite\" is required to write explorer data",
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("a validation result's recovery is written with its run's versions", {
  skip_if_not_installed("jsonlite")
  skip_validation_run()
  skip_if_no_bmm_model("mixture2p")
  run_dir <- withr::local_tempdir()
  result <- mock_validation(
    small_validation_plan(), run_dir, validation_mock_fitter()
  )
  out <- explorer_of(
    result$recovery,
    run_info = result$run_info, model = "mixture2p"
  )
  json <- out$json

  start <- result$run_info[result$run_info$when == "start", ]
  expect_identical(json$bmm_version, start$bmm_version)
  expect_identical(json$bmmtools_version, start$bmmtools_version)
  expect_identical(
    json$bmm_ref, if (is.na(start$bmm_ref)) NULL else start$bmm_ref
  )
  expect_length(json$run_record, nrow(result$run_info))

  # one allowlist: the card summary publishes the same keys of the same run
  card_path <- file.path(withr::local_tempdir(), "mock.json")
  write_card_summary(result, card_path)
  card <- jsonlite::read_json(card_path, simplifyVector = FALSE)
  expect_identical(
    lapply(json$run_record, names), lapply(card$run_record, names)
  )
  # the recovery's own cells name files in the run directory, and its
  # attribute a host
  expect_no_local_bytes(out$path, extra = c(run_dir, normalizePath(run_dir)))
})

test_that("the article's and the ezdm card's runs are written without leaks", {
  skip_if_not_installed("jsonlite")
  # the article assets are not in the built package
  assets <- test_path("..", "..", "vignettes", "articles", "assets")
  article <- file.path(assets, "recovery-ezdm.rds")
  card <- file.path(assets, "cards", "ezdm.rds")
  skip_if_not(file.exists(article) && file.exists(card))

  res <- readRDS(article)
  # this run's record names its host
  expect_identical(res$run_info$hostname, "Mac")
  out <- explorer_of(res$out, run_info = res$run_info, model = "ezdm")
  expect_no_local_bytes(out$path, extra = "Mac")
  expect_length(out$json$fits$estimate, nrow(res$out))

  result <- readRDS(card)
  out <- explorer_of(
    result$recovery,
    run_info = result$run_info, model = "ezdm"
  )
  expect_no_local_bytes(out$path)
  expect_length(out$json$fits$estimate, nrow(result$recovery))
})

test_that("design values are written exactly, so close designs stay apart", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  grid <- attr(x, "grid")
  # equal in their first four significant digits
  grid$n_trials <- c(12345, 12345, 12346, 12346)
  grid$n_subjects <- c(1.0000001, 1.0000002, 1.0000001, 1.0000002)
  attr(x, "grid") <- grid
  json <- explorer_of(x)$json

  rows <- explorer_table(json$design$rows)
  # a whole number reads back as an integer
  expect_identical(as.double(rows$n_trials), grid$n_trials)
  expect_identical(rows$n_subjects, grid$n_subjects)
  profiles <- explorer_table(json$profiles)
  expect_setequal(unique(profiles$n_trials), unique(grid$n_trials))
  expect_setequal(unique(profiles$n_subjects), unique(grid$n_subjects))
  # a measured number keeps 4 significant digits
  expect_identical(
    unlist(json$fits$estimate)[[1L]], signif(unname(x$estimate[[1L]]), 4L)
  )
})

test_that("the cells are those plot_design() counts for a filtered object", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  y <- x[x$condition %in% c("row-1", "row-2"), ]
  json <- explorer_of(y)$json

  cells <- attr(x, "cells")
  expect_identical(
    unlist(json$cells$condition),
    cells$condition[cells$condition %in% c("row-1", "row-2")]
  )
  expect_setequal(unlist(json$fits$condition), c("row-1", "row-2"))
})

test_that("levels are written population, sd, subject, correlation", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  attrs <- attributes(x)[c("cells", "grid", "correlations")]
  rows <- tibble::as_tibble(x)
  rows <- rows[order(match(rows$level, c("subject", "sd", "population"))), ]
  y <- new_bmmtools_recovery(rows, scale = "link", ci_level = 0.95)
  for (name in names(attrs)) attr(y, name) <- attrs[[name]]
  expect_identical(unique(y$level)[[1L]], "subject")

  json <- explorer_of(y)$json
  expect_named(json$terms, c("population", "sd", "subject", "correlation"))
})

test_that("missing and unknown values are written as null", {
  skip_if_not_installed("jsonlite")
  x <- design_fixture()
  cells <- attr(x, "cells")
  cells$fit_seconds <- NA_real_
  attr(x, "cells") <- cells
  json <- explorer_of(x)$json
  profiles <- explorer_table(json$profiles)
  expect_false("fit_seconds" %in% profiles$metric[profiles$level == "cells"])
  expect_null(json$model)

  x <- design_fixture()
  rows <- tibble::as_tibble(x)
  rows$ci_level[rows$condition == "row-1"] <- 0.9
  rows$estimate[[1L]] <- Inf
  y <- new_bmmtools_recovery(rows, scale = "link", ci_level = 0.95)
  for (name in c("cells", "grid")) attr(y, name) <- attr(x, name)
  json <- explorer_of(y)$json
  expect_null(json$ci_level)
  expect_null(json$fits$estimate[[1L]])
})
