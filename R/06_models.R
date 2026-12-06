#' Supervised sentiment classifiers on bag-of-words features
#'
#' Three model families, following Kazmaier and van Vuuren
#' (2020): naive Bayes (implemented from first principles), penalised
#' multinomial logistic regression (maximum entropy) via `glmnet`, and a
#' classification tree via `rpart`. Every fitting function returns an object
#' with a `predict_proba()` method so that evaluation is uniform.
#'
#' @keywords internal
NULL

#' Fit a naive Bayes classifier
#'
#' **Multinomial** event model (counts or TF-IDF weights \eqn{x_{dj}}):
#' \deqn{\hat\theta_{cj} = \frac{\sum_{d \in c} x_{dj} + \alpha}
#'   {\sum_{j'} \sum_{d \in c} x_{dj'} + \alpha V},\qquad
#'   \log p(c \mid x) \propto \log\hat\pi_c + \sum_j x_j \log\hat\theta_{cj}.}
#'
#' **Bernoulli** event model (presence \eqn{x_{dj} \in \{0,1\}}):
#' \deqn{\hat p_{cj} = \frac{\sum_{d \in c} x_{dj} + \alpha}{N_c + 2\alpha},\quad
#'   \log p(c \mid x) \propto \log\hat\pi_c +
#'   \sum_j [x_j \log\hat p_{cj} + (1-x_j)\log(1-\hat p_{cj})].}
#'
#' @param X Training feature matrix (documents x terms).
#' @param y Factor of training labels.
#' @param alpha Laplace (additive) smoothing parameter, > 0.
#' @param event `"multinomial"` or `"bernoulli"`.
#' @return An object of class `nb_fit`.
fit_naive_bayes <- function(X, y, alpha = 1, event = c("multinomial", "bernoulli")) {
  event <- match.arg(event)
  stopifnot(alpha > 0, nrow(X) == length(y))
  cls <- levels(y)
  log_prior <- log(as.numeric(table(y)) / length(y))
  if (event == "multinomial") {
    totals <- t(vapply(cls, function(c) as.numeric(Matrix::colSums(X[y == c, , drop = FALSE])),
                       numeric(ncol(X))))
    theta <- (totals + alpha) / (rowSums(totals) + alpha * ncol(X))
    params <- list(log_theta = log(theta))
  } else {
    B <- X; B@x <- rep(1, length(B@x))
    n_c <- as.numeric(table(y))
    df <- t(vapply(cls, function(c) as.numeric(Matrix::colSums(B[y == c, , drop = FALSE])),
                   numeric(ncol(X))))
    p <- (df + alpha) / (n_c + 2 * alpha)
    params <- list(log_p = log(p), log_1mp = log1p(-p))
  }
  structure(list(classes = cls, log_prior = log_prior, event = event,
                 alpha = alpha, params = params), class = "nb_fit")
}

#' Posterior class probabilities from a naive Bayes fit
#'
#' Uses the log-sum-exp trick for numerical stability.
#'
#' @param object An `nb_fit`.
#' @param X Feature matrix with the same columns as the training matrix.
#' @return Matrix of probabilities (documents x classes).
predict_proba.nb_fit <- function(object, X) {
  if (object$event == "multinomial") {
    S <- as.matrix(X %*% t(object$params$log_theta))
  } else {
    B <- X; B@x <- rep(1, length(B@x))
    S <- as.matrix(B %*% t(object$params$log_p - object$params$log_1mp))
    S <- sweep(S, 2, rowSums(object$params$log_1mp), "+")
  }
  S <- sweep(S, 2, object$log_prior, "+")
  P <- softmax(S)
  colnames(P) <- object$classes
  P
}

#' Generic for class-probability prediction
#'
#' @param object A fitted model.
#' @param X Feature matrix.
#' @return Matrix of class probabilities.
predict_proba <- function(object, X) UseMethod("predict_proba")

#' Fit a penalised multinomial logistic regression (maximum entropy)
#'
#' Minimises
#' \deqn{-\frac{1}{N}\sum_{d}\log p(y_d \mid x_d) +
#'   \lambda\Big[\frac{1-a}{2}\|B\|_F^2 + a\sum_{c,j}|\beta_{cj}|\Big],\quad
#'   p(c \mid x) = \frac{\exp(\beta_{0c} + x^\top\beta_c)}{\sum_{c'}\exp(\beta_{0c'} + x^\top\beta_{c'})},}
#' with \eqn{\lambda} chosen by K-fold cross-validated deviance.
#'
#' @param X Training feature matrix.
#' @param y Factor of training labels.
#' @param alpha Elastic-net mixing parameter \eqn{a} (1 = lasso, 0 = ridge).
#' @param nfolds Number of CV folds.
#' @param seed Integer seed for the fold assignment.
#' @return An object of class `glmnet_fit`.
fit_maxent <- function(X, y, alpha = 0.5, nfolds = 5L, seed = task_seed("glmnet")) {
  set_rng(seed)
  foldid <- sample(rep(seq_len(nfolds), length.out = length(y)))
  cv <- glmnet::cv.glmnet(X, y, family = "multinomial", alpha = alpha,
                          foldid = foldid, type.measure = "deviance")
  structure(list(cv = cv, classes = levels(y), alpha = alpha), class = "glmnet_fit")
}

#' Non-zero elastic-net coefficients of a fitted maximum-entropy model
#'
#' Extracts \eqn{\hat\beta_{cj}} at the cross-validated \eqn{\lambda_{\min}}
#' for every class \eqn{c}, dropping intercepts and exact zeros.
#'
#' @param object A `glmnet_fit` from [fit_maxent()].
#' @return Tibble with columns `class`, `term`, `beta`.
maxent_coefficients <- function(object) {
  stopifnot(inherits(object, "glmnet_fit"), requireNamespace("glmnet", quietly = TRUE))
  co <- stats::coef(object$cv, s = "lambda.min")
  purrr::imap_dfr(co, function(m, cls) {
    tibble::tibble(class = cls, term = rownames(m), beta = as.numeric(m))
  }) |>
    dplyr::filter(term != "(Intercept)", beta != 0)
}

#' @rdname predict_proba
predict_proba.glmnet_fit <- function(object, X) {
  p <- stats::predict(object$cv, newx = X, s = "lambda.min", type = "response")
  p <- p[, , 1, drop = TRUE]
  if (is.null(dim(p))) p <- matrix(p, nrow = 1)
  p[, object$classes, drop = FALSE]
}

#' Fit a classification tree (CART) pruned by cross-validation
#'
#' Grows a tree using Gini impurity \eqn{G = \sum_c p_c(1-p_c)} and prunes it
#' at the complexity parameter minimising the 10-fold cross-validated error.
#'
#' @param X Training feature matrix.
#' @param y Factor of training labels.
#' @param seed Integer seed for rpart's internal CV.
#' @return An object of class `tree_fit`.
fit_tree <- function(X, y, seed = task_seed("rpart")) {
  set_rng(seed)
  df <- as.data.frame(as.matrix(X), check.names = TRUE)
  names_map <- stats::setNames(colnames(X), names(df))
  df$.y <- y
  fit <- rpart::rpart(.y ~ ., data = df, method = "class",
                      control = rpart::rpart.control(cp = 0.001, xval = 10))
  best_cp <- fit$cptable[which.min(fit$cptable[, "xerror"]), "CP"]
  structure(list(fit = rpart::prune(fit, cp = best_cp), names_map = names_map,
                 classes = levels(y)), class = "tree_fit")
}

#' @rdname predict_proba
predict_proba.tree_fit <- function(object, X) {
  df <- as.data.frame(as.matrix(X))
  names(df) <- names(object$names_map)
  p <- stats::predict(object$fit, newdata = df, type = "prob")
  p[, object$classes, drop = FALSE]
}

#' Convert class probabilities into hard predictions
#'
#' Bayes rule under 0-1 loss: \eqn{\hat y = \arg\max_c \hat p(c \mid x)}.
#'
#' @param P Probability matrix with class column names.
#' @return Factor of predicted classes.
proba_to_class <- function(P) {
  factor(colnames(P)[max.col(P, ties.method = "first")], levels = colnames(P))
}

#' Evaluate predicted probabilities against labels
#'
#' Adds the Hand-Till multiclass AUC (the average of pairwise AUCs) to the
#' metrics of [class_metrics()].
#'
#' @param P Probability matrix.
#' @param y Factor of true labels.
#' @return One-row tibble with accuracy, macro_f1, kappa, auc.
evaluate_proba <- function(P, y) {
  m <- class_metrics(y, proba_to_class(P))$overall
  auc <- yardstick::roc_auc_vec(truth = factor(y, levels = colnames(P)),
                                estimate = P, estimator = "hand_till")
  dplyr::mutate(m, auc = auc)
}

#' Run the full experiment grid on the validation set
#'
#' For each (n-gram, representation, model) combination: build features on
#' the training split, fit the model, and score it on the validation split.
#'
#' @param tidy Tidy tokens for labelled tweets.
#' @param splits Tibble with `tweet_id`, `label`, `split`.
#' @param k Vocabulary size.
#' @return Tibble of validation metrics, one row per experiment.
run_experiments <- function(tidy, splits, k = 500L) {
  grid <- tidyr::expand_grid(ngram = c("uni", "unibi"),
                             representation = c("bernoulli", "count", "tfidf"))
  purrr::pmap_dfr(grid, function(ngram, representation) {
    f <- build_features(tidy, splits, ngram, representation, k)
    nb_event <- if (representation == "bernoulli") "bernoulli" else "multinomial"
    models <- list(
      `Naive Bayes` = fit_naive_bayes(f$X$train, f$y$train, event = nb_event),
      `MaxEnt (elastic net)` = fit_maxent(f$X$train, f$y$train),
      `Classification tree` = fit_tree(f$X$train, f$y$train)
    )
    purrr::imap_dfr(models, function(m, name) {
      evaluate_proba(predict_proba(m, f$X$valid), f$y$valid) |>
        dplyr::mutate(model = name, ngram = ngram, representation = representation,
                      .before = 1)
    })
  })
}

#' Refit the selected configuration and evaluate on the test set
#'
#' The selected (n-gram, representation, model) is refitted on train +
#' validation, then evaluated once on the untouched test split, both against
#' the annotated labels and against the true (simulated) sentiment.
#'
#' @param tidy Tidy tokens for all tweets.
#' @param splits Labelled tweets with `split`, `label`, `sentiment_true`.
#' @param best One-row tibble with `model`, `ngram`, `representation`.
#' @param k Vocabulary size.
#' @return A list with the fitted model, feature metadata and test metrics.
fit_final_bow <- function(tidy, splits, best, k = 500L) {
  s2 <- dplyr::mutate(splits, split = factor(ifelse(.data$split == "test", "test", "train"),
                                              levels = c("train", "valid", "test")))
  f <- build_features(tidy, s2, best$ngram, best$representation, k)
  nb_event <- if (best$representation == "bernoulli") "bernoulli" else "multinomial"
  model <- switch(best$model,
                  `Naive Bayes` = fit_naive_bayes(f$X$train, f$y$train, event = nb_event),
                  `MaxEnt (elastic net)` = fit_maxent(f$X$train, f$y$train),
                  `Classification tree` = fit_tree(f$X$train, f$y$train))
  P <- predict_proba(model, f$X$test)
  test_ids <- rownames(f$X$test)
  truth <- splits$sentiment_true[match(test_ids, splits$tweet_id)]
  list(model = model, features = f[c("vocab", "idf", "ngram", "representation")],
       test_ids = test_ids, test_proba = P,
       metrics_label = evaluate_proba(P, f$y$test),
       metrics_truth = evaluate_proba(P, truth))
}

#' Apply a fitted bag-of-words model to new tweets
#'
#' @param final Output of [fit_final_bow()].
#' @param tidy Tidy unigram tokens of the new tweets.
#' @param ids Tweet ids to score.
#' @return Probability matrix (rows in the order of `ids`).
predict_bow <- function(final, tidy, ids) {
  toks <- if (final$features$ngram == "unibi") add_bigrams(tidy) else tidy
  X <- count_matrix(toks, ids, final$features$vocab)
  X <- represent(X, final$features$representation, final$features$idf)
  predict_proba(final$model, X)
}
