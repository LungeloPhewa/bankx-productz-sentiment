# Sourced automatically by testthat before the tests run (working directory
# is tests/testthat). Makes the documented functions in R/ available, so the
# tests run identically from `make test`, `testthat::test_dir()` or the
# Reproducibility chapter.
for (f in list.files(testthat::test_path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)) {
  source(f, local = FALSE)
}
