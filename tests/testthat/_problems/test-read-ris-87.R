# Extracted from test-read-ris.R:87

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "risr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
date <- \(...) read_test("TY  - JOUR", ..., "ER  - ")$date
