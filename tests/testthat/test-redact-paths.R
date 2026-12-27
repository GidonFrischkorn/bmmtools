test_that("a path in a message becomes the file name, or <path>", {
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
      "a Windows path with slashes", "C:/Users/Ann/AppData/fit.rds",
      "fit.rds"
    ),
    list("the end of a sentence", "wrote /tmp/x/out.csv.", "wrote out.csv."),
    list("a line number", "at /Users/ann/x/fit.rds:12:3", "at fit.rds:12:3"),
    list(
      "a name with spaces", "/Users/ann/My Documents/fit model.rds failed",
      "fit model.rds failed"
    ),
    list("a tilde path", "~/x/model.stan broke", "model.stan broke"),
    list(
      "the home directory",
      paste0("in ", path.expand("~"), "/work/m.R"), "in m.R"
    ),
    list("no path", "mock sampler failure", "mock sampler failure"),
    list("a relative path", "see R/grid.R line 3", "see R/grid.R line 3"),
    list("a URL", "https://example.org/tmp/x", "https://example.org/tmp/x"),
    list(
      "a URL with a home directory",
      "https://github.com/home/bob/issues",
      "https://github.com/home/bob/issues"
    ),
    list(
      "a URL with the user name",
      paste0("https://", Sys.info()[["user"]], ".github.io/bmmtools/a.html"),
      paste0("https://", Sys.info()[["user"]], ".github.io/bmmtools/a.html")
    ),
    list("a fraction", "1/2", "1/2"),
    list("a ratio in prose", "3/4 chains", "3/4 chains"),
    list("a formula", "y ~ a/b + c", "y ~ a/b + c")
  )
  for (case in cases) {
    expect_identical(redact_local_paths(case[[2]]), case[[3]], info = case[[1]])
  }
  expect_identical(redact_local_paths(NA_character_), NA_character_)
  expect_identical(redact_local_paths(character()), character())
})

test_that("a user name is removed from a path and kept in a word", {
  cases <- list(
    list("data", "trials/data per subject", "trials/data per subject"),
    list("data", "no file /srv/data/x.csv", "no file x.csv"),
    list("lib", "/opt/R/library/libs/x.so", "/opt/R/library/libs/x.so"),
    list("lib", "cannot open /opt/lib/x.so", "cannot open x.so")
  )
  for (case in cases) {
    local_mocked_bindings(
      Sys.info = function() c(user = case[[1]]), .package = "base"
    )
    expect_identical(
      redact_local_paths(case[[2]]), case[[3]],
      info = paste(case[[1]], case[[2]])
    )
  }
})

test_that("the run's directory goes wherever it lies, only as a path", {
  dir <- "/srv/lab/my run"
  expect_identical(
    redact_local_paths(paste0("could not compile ", dir, "/a/model.stan"), dir),
    "could not compile model.stan"
  )
  expect_identical(
    redact_local_paths(paste0("in ", dir, " it failed"), dir),
    "in <path> it failed"
  )
  expect_identical(
    redact_local_paths("the output was without errors", dir = "out"),
    "the output was without errors"
  )
})

test_that("a web address keeps the user name, a path beside it does not", {
  local_mocked_bindings(
    Sys.info = function() c(user = "anna"), .package = "base"
  )
  address <- "https://github.com/anna/x/blob/main/a.R"
  same <- c(
    address, paste0("(", address, ")."), "http://example.org:8080/anna/a.R",
    "https://example.org/get?file=/anna/a.R", "git+ssh://git@example.org/anna/x"
  )
  for (text in same) {
    expect_identical(redact_local_paths(text), text, info = text)
  }
  both <- list(
    c(paste(address, "on /srv/anna/y.csv"), paste(address, "on y.csv")),
    c(paste("/srv/anna/y.csv from", address), paste("y.csv from", address)),
    c(paste0(address, ",/srv/anna/y.csv"), paste0(address, ",y.csv")),
    c(
      paste0("f('", address, "', '/srv/anna/y.csv')"),
      paste0("f('", address, "', 'y.csv')")
    ),
    # a file address is a local path, whichever pattern finds it
    c("file:///Users/anna/data/y.csv", "file://y.csv"),
    c("file:///srv/anna/y.csv", "file://y.csv")
  )
  for (case in both) {
    expect_identical(redact_local_paths(case[[1]]), case[[2]], info = case[[1]])
  }
  # two slashes do not make an address of a drive, a file or a database file
  paths <- c(
    "D://data/anna/y.csv", "file://server/anna/y.csv", "sqlite:///srv/anna/y.db"
  )
  for (text in paths) {
    expect_no_match(redact_local_paths(text), "anna", fixed = TRUE, info = text)
  }
})
