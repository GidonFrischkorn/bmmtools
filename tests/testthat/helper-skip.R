# bmm's models arrive one at a time, on `develop` before CRAN, so a test is
# guarded by the symbols it calls: an installed bmm says nothing about a model,
# and a version number would be a guess that keeps skipping once it is wrong.

# the constructor and `r<model>()` always, `d<model>()` for a test that calls a
# density adapter: a guard on fewer symbols than the test calls turns a skip
# into an error
skip_if_no_bmm_model <- function(model, density = FALSE) {
  testthat::skip_if_not_installed("bmm")
  wanted <- c(model, paste0("r", model))
  if (density) {
    wanted <- c(wanted, paste0("d", model))
  }
  ns <- asNamespace("bmm")
  missing <- wanted[!vapply(
    wanted, exists, logical(1),
    envir = ns, inherits = FALSE
  )]
  testthat::skip_if(
    length(missing) > 0,
    sprintf(
      "installed bmm does not export %s", paste(missing, collapse = ", ")
    )
  )
}
