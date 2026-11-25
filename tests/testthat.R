# Run the tests from any folder: Rscript tests/testthat.R
suppressPackageStartupMessages({
  library(testthat)
  library(data.table)
})
here <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(arg)) dirname(normalizePath(sub("^--file=", "", arg[1]))) else "tests"
})
test_dir(file.path(here, "testthat"), reporter = "summary", stop_on_failure = TRUE)
