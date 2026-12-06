test_that("simulation is deterministic given the seed", {
  a <- simulate_tweets(n = 300, n_labelled = 100, seed = 1L)
  b <- simulate_tweets(n = 300, n_labelled = 100, seed = 1L)
  expect_identical(a, b)
})

test_that("simulation returns valid structure and annotations", {
  d <- simulate_tweets(n = 500, n_labelled = 200, seed = 2L)
  expect_equal(nrow(d), 500)
  expect_equal(sum(d$labelled), 200)
  expect_true(all(levels(d$sentiment_true) == SENTIMENT_LEVELS))
  expect_true(all(is.na(d$label[!d$labelled])))
  expect_false(anyNA(d$label[d$labelled]))
  expect_true(all(d$retweets <= d$likes))
})

test_that("aspect probabilities are valid distributions", {
  p <- aspect_probabilities(as.Date(c("2025-03-01", "2025-06-20", "2025-09-02")))
  expect_equal(unname(rowSums(p)), c(1, 1, 1))
  expect_gt(p[2, "app"], p[1, "app"])  # bug window raises app share
})
