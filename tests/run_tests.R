# ==============================================================================
# tests/run_tests.R
# Automated test runner for unit and integration tests.
# Run from repository root: Rscript tests/run_tests.R
# ==============================================================================

suppressPackageStartupMessages({
  library(testthat)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(tibble)
  library(zoo)
  library(forecast)
  library(tseries)
  library(urca)
  library(vars)
  library(strucchange)
  library(ranger)
  library(xgboost)
  library(kernlab)
  library(glmnet)
})

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f, local = FALSE)
}

PROJ_ROOT <<- normalizePath(".", winslash = "/")
p_root <<- function(...) file.path(PROJ_ROOT, ...)

cat("=== Running Unit Tests (tests/unit) ===\n")
testthat::test_dir("tests/unit", stop_on_failure = TRUE)

cat("\n=== Running Integration Tests (tests/integration) ===\n")
testthat::test_dir("tests/integration", stop_on_failure = TRUE)

cat("\nALL UNIT & INTEGRATION TESTS PASSED.\n")
