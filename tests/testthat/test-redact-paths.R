test_that("a path in a message becomes the file name, or <path>", {
  home <- path.expand("~")
  cases <- list(
    list(
      "a Unix file", "could not compile /Users/ann/proj/model.stan",
      "could not compile model.stan"
    ),
    list(
      "a path in quotes", "cannot open '/home/bob/data/fit.rds' now",
      "cannot open 'fit.rds' now"
    ),
    list(
      "two paths", "from /var/folders/ab/T/a.stan to /tmp/run/b.stan",
      "from a.stan to b.stan"
    ),
    list("a directory", "no such dir /private/tmp/run", "no such dir <path>"),
    list(
      "a Windows path", "failed: C:\\Users\\Ann\\AppData\\fit.rds",
      "failed: fit.rds"
    ),
    list(
      "the end of a sentence", "wrote /tmp/x/out.csv.", "wrote out.csv."
    ),
    list(
      "the home directory", paste0("in ", home, "/work/m.R"), "in m.R"
    ),
    list("no path", "mock sampler failure", "mock sampler failure"),
    list("a relative path", "see R/grid.R line 3", "see R/grid.R line 3")
  )
  for (case in cases) {
    expect_identical(redact_local_paths(case[[2]]), case[[3]], info = case[[1]])
  }
  expect_identical(redact_local_paths(NA_character_), NA_character_)
  expect_identical(redact_local_paths(character()), character())
})

test_that("redact_local_paths() removes the run's directory wherever it is", {
  dir <- file.path(withr::local_tempdir(), "my run")
  dir.create(dir)
  text <- paste0("could not compile ", normalizePath(dir), "/model.stan")
  expect_identical(
    redact_local_paths(text, dir), "could not compile model.stan"
  )
})
