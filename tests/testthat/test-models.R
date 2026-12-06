test_that("softmax rows sum to one and are stable for large inputs", {
  P <- softmax(matrix(c(1000, 1001, 1002, 0, 0, 0), nrow = 2, byrow = TRUE))
  expect_equal(rowSums(P), c(1, 1))
  expect_true(all(is.finite(P)))
})

test_that("multinomial naive Bayes matches a hand calculation", {
  # two classes, two terms, alpha = 1
  X <- Matrix::Matrix(c(2, 0,
                        0, 3), nrow = 2, byrow = TRUE, sparse = TRUE)
  y <- factor(c("a", "b"))
  fit <- fit_naive_bayes(X, y, alpha = 1, event = "multinomial")
  # theta_a = (2+1, 0+1)/(2+2) = (0.75, 0.25)
  expect_equal(exp(fit$params$log_theta["a", ]), c(0.75, 0.25), ignore_attr = TRUE)
  P <- predict_proba(fit, Matrix::Matrix(c(1, 0), nrow = 1, sparse = TRUE))
  # p(a|x) = 0.5*0.75 / (0.5*0.75 + 0.5*0.2)
  expect_equal(unname(P[1, "a"]), 0.75 / (0.75 + 0.2))
})

test_that("class_metrics computes accuracy, macro-F1 and kappa correctly", {
  t <- factor(c("a", "a", "b", "b"), levels = c("a", "b"))
  e <- factor(c("a", "b", "b", "b"), levels = c("a", "b"))
  m <- class_metrics(t, e)$overall
  expect_equal(m$accuracy, 0.75)
  # F1_a = 2/3, F1_b = 0.8
  expect_equal(m$macro_f1, (2 / 3 + 0.8) / 2)
  # po = 0.75, pe = (2*1 + 2*3)/16 = 0.5
  expect_equal(m$kappa, 0.5)
})

test_that("adjusted Rand index is 1 for identical and ~0 for independent partitions", {
  expect_equal(adjusted_rand_index(c(1, 1, 2, 2), c("x", "x", "y", "y")), 1)
  set.seed(1)
  expect_lt(abs(adjusted_rand_index(sample(1:5, 5000, TRUE), sample(1:5, 5000, TRUE))), 0.01)
})

test_that("EM for the mixture of unigrams increases the log-likelihood monotonically", {
  set.seed(2)
  X <- Matrix::rsparsematrix(200, 30, density = 0.15, rand.x = function(n) rpois(n, 2) + 1)
  f <- fit_mixture_unigrams(X, K = 3, starts = 1, max_iter = 50)
  expect_true(all(diff(f$trace) >= -1e-8))
})

test_that("task seeds are distinct and stable", {
  expect_identical(task_seed("simulate"), task_seed("simulate"))
  expect_false(task_seed("simulate") == task_seed("split"))
})
