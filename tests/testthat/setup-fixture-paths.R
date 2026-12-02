# Only test fixtures resolve these two path constructors in testthat's environment.
# Package code and dependencies continue to see base R's session directory.
# The test suite manages this directory, including relative paths derived from it.
appusage_fixture_root <- withr::local_tempdir(pattern = "au",
  .local_envir = testthat::teardown_env())
tempdir <- function() appusage_fixture_root
tempfile <- function(pattern = "file", tmpdir = appusage_fixture_root, fileext = "") {
  base::tempfile(pattern, tmpdir, fileext)
}
