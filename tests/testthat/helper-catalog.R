fixture_dir <- function() {
  testthat::test_path("fixtures/phs000280_sample")
}

with_temp_catalog <- function(code) {
  old <- Sys.getenv("HSGEN_APP_DATA", unset = NA)
  tmp <- tempfile("hsgen_test_")
  dir.create(tmp)
  Sys.setenv(HSGEN_APP_DATA = tmp)
  on.exit({
    if (is.na(old)) Sys.unsetenv("HSGEN_APP_DATA") else Sys.setenv(HSGEN_APP_DATA = old)
    unlink(tmp, recursive = TRUE)
  }, add = TRUE)
  force(code)
}
