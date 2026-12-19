# The cell explorer's JavaScript has its own tests, run by node. A node that
# is on the PATH but cannot run (a version manager's shim in a sandbox, say)
# skips the test as an absent one does.

test_that("the explorer's JavaScript passes its node tests", {
  skip_on_cran()
  skip_if_not_installed("processx")
  tests <- system.file("explorer", "tests", package = "bmmtools")
  skip_if(!nzchar(tests), "The explorer's JavaScript tests are not installed.")
  node <- Sys.which("node")
  skip_if(!nzchar(node), "node is not on the PATH.")
  probe <- tryCatch(
    processx::run(node, "--version", timeout = 30, error_on_status = FALSE),
    error = function(e) list(status = -1L)
  )
  skip_if(!identical(probe$status, 0L), "node is on the PATH but does not run.")

  files <- list.files(tests, pattern = "\\.test\\.mjs$", full.names = TRUE)
  expect_gt(length(files), 0L)
  # processx kills the process tree on timeout, which node --test, ignoring
  # SIGTERM, would otherwise outlive
  run <- processx::run(
    node, c("--test", files),
    timeout = 120, error_on_status = FALSE, cleanup_tree = TRUE
  )
  expect(
    identical(run$status, 0L),
    paste0("node --test exited ", run$status, ":\n", run$stdout, run$stderr)
  )
})
