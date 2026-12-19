# The byte check of a file a JSON writer wrote: no path, user or machine of
# this session in it. A writer keeps them out by its shape and its allowlist;
# the bytes also see a field added after the allowlist was written. `extra`
# names strings of the test's own, such as its run directory.
expect_no_local_bytes <- function(path, extra = NULL) {
  bytes <- readBin(path, "raw", file.size(path))
  leaks <- unique(c(
    extra, "/Users/", "/private/", tempdir(), normalizePath(tempdir()),
    Sys.info()[["user"]], Sys.info()[["nodename"]]
  ))
  for (leak in leaks) {
    hits <- length(grepRaw(leak, bytes, fixed = TRUE, all = TRUE))
    expect(
      hits == 0L,
      sprintf("%s holds \"%s\" %d time(s).", basename(path), leak, hits)
    )
  }
  invisible(path)
}
