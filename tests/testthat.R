# Run with `make test` or `Rscript tests/testthat.R` from the project root.
# tests/testthat/setup.R sources the functions in R/.
library(testthat)
test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
