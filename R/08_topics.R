#' Topic modelling with latent Dirichlet allocation
#'
#' Fits LDA (Blei, Ng and Jordan, 2003) to the document-term matrix, chooses
#' the number of topics by cross-validated held-out perplexity, summarises
#' topics by probability and by relevance (Sievert and Shirley, 2014), and -
#' because the corpus is simulated - measures how well the discovered topics
#' recover the true aspects.
#'
#' @keywords internal
NULL

#' Tokens that carry no aspect information
#'
#' Removed before topic modelling so that topics describe *what* customers
#' talk about rather than *how* they feel or which account they tag.
TOPIC_STOP <- c("product", "z", "productz", "#productz", "bankx", "@bankx", "@bankx_help",
                "#bankx", "#banking", "#fintech", "#mzansi", "num", "dear", "hey",
                "honestly", "update", "emo_angry", "emo_love", "emo_clap",
                "emo_thinking", "emo_upsidedown", "#fail", "#bankxfail",
                "#happycustomer", "smh", "thanks", "please", "not", "no", "but",
                "very", "really", "still", "again", "too", "never", "fix", "sort")

#' Words removed before topic modelling
#'
#' Topics should describe *what* customers discuss, not *how they feel*, so
#' the full (unamended) stop-word list, every polar word in the sentiment
#' lexicon and [TOPIC_STOP] are removed. (For sentiment classification the
#' opposite choice is made: polar words are kept.)
#'
#' @return Character vector of words.
topic_drop_words <- function() {
  unique(c(TOPIC_STOP, tidytext::stop_words$word, build_lexicon(TRUE)$word))
}

#' Build the document-term matrix used for topic models
#'
#' Removes [topic_drop_words()], hashtags and mentions, keeps terms appearing
#' in at least `min_df` documents and at most a fraction `max_df` of
#' documents (Kazmaier and van Vuuren, 2020), then drops empty documents.
#'
#' @param tidy Tidy tokens.
#' @param min_df Minimum document frequency.
#' @param max_df Maximum document proportion.
#' @return A `DocumentTermMatrix`.
build_topic_dtm <- function(tidy, min_df = 5L, max_df = 0.5) {
  tok <- dplyr::filter(tidy, !.data$word %in% topic_drop_words(), !grepl("^#|^@", .data$word))
  n_docs <- dplyr::n_distinct(tok$tweet_id)
  keep <- tok |>
    dplyr::distinct(.data$tweet_id, .data$word) |>
    dplyr::count(.data$word) |>
    dplyr::filter(.data$n >= min_df, .data$n / n_docs <= max_df) |>
    dplyr::pull(.data$word)
  tok |>
    dplyr::filter(.data$word %in% keep) |>
    dplyr::count(.data$tweet_id, .data$word) |>
    tidytext::cast_dtm(.data$tweet_id, .data$word, .data$n)
}

#' Gibbs-sampler control settings used for every LDA fit
#'
#' Symmetric Dirichlet priors \eqn{\alpha} (document-topic) and \eqn{\eta}
#' (topic-word, called `delta` in topicmodels). A small \eqn{\alpha} favours
#' tweets dominated by few topics, which suits very short documents.
#'
#' @param seed Integer seed.
#' @param quick Use fewer iterations (for cross-validation).
#' @return A control list for `topicmodels::LDA()`.
lda_control <- function(seed, quick = FALSE) {
  list(seed = seed, alpha = 0.1, delta = 0.1,
       burnin = if (quick) 300L else 1000L,
       iter = if (quick) 1000L else 3000L, thin = 100L)
}

#' Cross-validated held-out perplexity over a grid of K
#'
#' For each fold, LDA is fitted to the training documents and the held-out
#' perplexity
#' \deqn{\mathrm{perp}(D_{test}) = \exp\Big\{-\frac{\sum_d \log p(\mathbf w_d)}{\sum_d N_d}\Big\}}
#' is computed on the test documents (lower is better).
#'
#' @param dtm A `DocumentTermMatrix`.
#' @param ks Integer vector of topic numbers.
#' @param folds Number of folds.
#' @param seed Integer seed.
#' @return Tibble with `k`, `fold`, `perplexity`.
cv_perplexity <- function(dtm, ks = 2:10, folds = 5L, seed = task_seed("lda_cv")) {
  set_rng(seed)
  fold_id <- sample(rep(seq_len(folds), length.out = nrow(dtm)))
  tidyr::expand_grid(k = ks, fold = seq_len(folds)) |>
    dplyr::mutate(perplexity = purrr::map2_dbl(.data$k, .data$fold, function(k, f) {
      fit <- topicmodels::LDA(dtm[fold_id != f, ], k = k, method = "Gibbs",
                              control = lda_control(seed + k, quick = TRUE))
      topicmodels::perplexity(fit, newdata = dtm[fold_id == f, ],
                              control = lda_control(seed + k, quick = TRUE))
    }))
}

#' Summarise cross-validated perplexity by K
#'
#' @param cv Output of [cv_perplexity()].
#' @return Tibble with `k`, `mean` and `se` of held-out perplexity.
summarise_perplexity <- function(cv) {
  cv |>
    dplyr::group_by(.data$k) |>
    dplyr::summarise(mean = mean(.data$perplexity),
                     se = stats::sd(.data$perplexity) / sqrt(dplyr::n()), .groups = "drop")
}

#' Choose the number of topics by BIC of the mixture of unigrams
#'
#' Held-out LDA perplexity typically keeps decreasing in K on short texts, so
#' it does not identify K. The mixture of unigrams has a proper likelihood,
#' so we choose
#' \deqn{\hat K = \arg\min_K \; \mathrm{BIC}(K) = -2\ell(\hat\Theta_K) + \big[(K-1) + K(V-1)\big]\log N,}
#' and use the same K for LDA.
#'
#' @param dtm A `DocumentTermMatrix`.
#' @param ks Integer vector of candidate K.
#' @param starts Random restarts per K.
#' @return A list with chosen `k` and a `table` of `k`, `loglik`, `n_par`, `bic`.
select_k_bic <- function(dtm, ks = 3:12, starts = 3L) {
  X <- dtm_to_sparse(dtm)
  tab <- purrr::map_dfr(ks, function(K) {
    f <- fit_mixture_unigrams(X, K, starts = starts, seed = task_seed("mou") + K)
    tibble::tibble(k = K, loglik = f$loglik, n_par = (K - 1) + K * (ncol(X) - 1), bic = f$bic)
  })
  list(k = tab$k[which.min(tab$bic)], table = tab)
}

#' Fit the final LDA model by collapsed Gibbs sampling
#'
#' The collapsed sampler draws each token's topic from
#' \deqn{p(z_i = k \mid \mathbf z_{-i}, \mathbf w) \propto
#'   (n_{d,k}^{-i} + \alpha)\,\frac{n_{k,w_i}^{-i} + \eta}{n_{k,\cdot}^{-i} + V\eta},}
#' and estimates \eqn{\hat\phi_{kw} = (n_{kw}+\eta)/(n_{k\cdot}+V\eta)} and
#' \eqn{\hat\theta_{dk} = (n_{dk}+\alpha)/(N_d+K\alpha)}.
#'
#' @param dtm A `DocumentTermMatrix`.
#' @param k Number of topics.
#' @param seed Integer seed.
#' @return An `LDA_Gibbs` object.
fit_lda <- function(dtm, k, seed = task_seed("lda")) {
  topicmodels::LDA(dtm, k = k, method = "Gibbs", control = lda_control(seed))
}

#' Convert a DocumentTermMatrix to a sparse Matrix
#'
#' @param dtm A `DocumentTermMatrix` (simple triplet matrix).
#' @return A `dgCMatrix` with the same dimnames.
dtm_to_sparse <- function(dtm) {
  Matrix::sparseMatrix(i = dtm$i, j = dtm$j, x = dtm$v, dims = c(dtm$nrow, dtm$ncol),
                       dimnames = unname(dtm$dimnames))
}

#' Mixture of unigrams fitted by the EM algorithm
#'
#' Each document belongs to exactly one latent topic \eqn{z_d}, with
#' \eqn{p(\mathbf w_d) = \sum_k \pi_k \prod_w \beta_{kw}^{n_{dw}}}
#' (Lecture 8, "mixture of unigrams"). EM alternates
#'
#' * **E-step**: \eqn{r_{dk} = \pi_k \prod_w \beta_{kw}^{n_{dw}} / \sum_{k'} \pi_{k'} \prod_w \beta_{k'w}^{n_{dw}}};
#' * **M-step**: \eqn{\pi_k = \frac1N \sum_d r_{dk}},
#'   \eqn{\beta_{kw} = (\sum_d r_{dk} n_{dw} + \eta)/(\sum_d r_{dk} N_d + V\eta)}
#'   (the MAP estimate under a symmetric Dirichlet(\eqn{1+\eta}) prior),
#'
#' and the observed-data log-likelihood never decreases. Several random
#' starts are run and the best local optimum is kept.
#'
#' @param X Sparse document-term count matrix.
#' @param K Number of mixture components.
#' @param eta Additive smoothing for \eqn{\beta}.
#' @param starts Number of random restarts.
#' @param max_iter Maximum EM iterations per start.
#' @param tol Relative convergence tolerance on the log-likelihood.
#' @param seed Integer seed.
#' @return A list with `pi`, `beta` (K x V), `resp` (N x K), `loglik`,
#'   `iterations`, `trace` (log-likelihood path of the best start) and `bic`.
fit_mixture_unigrams <- function(X, K, eta = 0.1, starts = 5L, max_iter = 300L,
                                 tol = 1e-7, seed = task_seed("mou")) {
  set_rng(seed)
  N <- nrow(X); V <- ncol(X)
  best <- NULL
  for (s in seq_len(starts)) {
    R <- matrix(stats::runif(N * K), N, K); R <- R / rowSums(R)
    trace <- numeric(0)
    for (it in seq_len(max_iter)) {
      pi_k <- colSums(R) / N
      B <- t(as.matrix(Matrix::crossprod(X, R))) + eta
      B <- B / rowSums(B)
      L <- as.matrix(X %*% t(log(B)))
      L <- sweep(L, 2, log(pi_k), "+")
      m <- apply(L, 1, max)
      ll <- sum(m + log(rowSums(exp(L - m))))
      R <- exp(L - m); R <- R / rowSums(R)
      trace <- c(trace, ll)
      if (it > 1 && abs(trace[it] - trace[it - 1]) < tol * abs(trace[it])) break
    }
    if (is.null(best) || ll > best$loglik) {
      colnames(B) <- colnames(X)
      best <- list(pi = pi_k, beta = B, resp = R, loglik = ll, iterations = it, trace = trace)
    }
  }
  n_par <- (K - 1) + K * (V - 1)
  best$bic <- -2 * best$loglik + n_par * log(N)
  rownames(best$resp) <- rownames(X)
  best
}

#' Term relevance for topic interpretation
#'
#' \deqn{r(w, k \mid \lambda) = \lambda \log\phi_{kw} + (1-\lambda)\log\frac{\phi_{kw}}{p_w},}
#' where \eqn{\phi_{kw}} is the topic-word probability and \eqn{p_w} the
#' marginal corpus probability of word \eqn{w} (Sievert and Shirley, 2014).
#' \eqn{\lambda = 1} ranks by probability, \eqn{\lambda = 0} by lift.
#'
#' @param lda Fitted LDA model.
#' @param dtm The DTM used for fitting (for marginal frequencies).
#' @param lambda Weight in \[0, 1\].
#' @param n Number of terms per topic.
#' @return Tibble with `topic`, `term`, `beta`, `lift`, `relevance`.
topic_relevance <- function(lda, dtm, lambda = 0.6, n = 10L) {
  beta <- tidytext::tidy(lda, matrix = "beta")
  relevance_table(beta, dtm, lambda, n)
}

#' Relevance table for the mixture of unigrams
#'
#' @param mou Output of [fit_mixture_unigrams()].
#' @inheritParams topic_relevance
#' @return Tibble with `topic`, `term`, `beta`, `lift`, `relevance`.
mou_relevance <- function(mou, dtm, lambda = 0.6, n = 10L) {
  B <- mou$beta
  beta <- tibble::tibble(topic = rep(seq_len(nrow(B)), times = ncol(B)),
                         term = rep(colnames(B), each = nrow(B)),
                         beta = as.vector(B))
  relevance_table(beta, dtm, lambda, n)
}

#' Shared relevance computation
#'
#' @param beta Tidy topic-term probabilities (`topic`, `term`, `beta`).
#' @inheritParams topic_relevance
#' @return Tibble with `topic`, `term`, `beta`, `lift`, `relevance`.
relevance_table <- function(beta, dtm, lambda, n) {
  pw <- slam::col_sums(dtm) / sum(slam::col_sums(dtm))
  beta |>
    dplyr::mutate(p_w = unname(pw[.data$term]),
                  lift = .data$beta / .data$p_w,
                  relevance = lambda * log(.data$beta) + (1 - lambda) * log(.data$lift)) |>
    dplyr::group_by(.data$topic) |>
    dplyr::slice_max(.data$relevance, n = n, with_ties = FALSE) |>
    dplyr::ungroup()
}

#' Dominant topic of each document
#'
#' @param lda Fitted LDA model.
#' @return Tibble with `tweet_id`, `topic` (argmax of gamma) and `gamma_max`.
dominant_topics <- function(lda) {
  tidytext::tidy(lda, matrix = "gamma") |>
    dplyr::group_by(.data$document) |>
    dplyr::slice_max(.data$gamma, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(tweet_id = .data$document, topic = .data$topic, gamma_max = .data$gamma)
}

#' Dominant component of each document under the mixture of unigrams
#'
#' @param mou Output of [fit_mixture_unigrams()].
#' @return Tibble with `tweet_id`, `topic` (argmax of the responsibilities)
#'   and `gamma_max` (the maximal responsibility).
mou_dominant <- function(mou) {
  tibble::tibble(tweet_id = rownames(mou$resp), topic = max.col(mou$resp),
                 gamma_max = apply(mou$resp, 1, max))
}

#' Adjusted Rand index between two partitions
#'
#' \deqn{\mathrm{ARI} = \frac{\sum_{ij}\binom{n_{ij}}{2} - \big[\sum_i\binom{a_i}{2}\sum_j\binom{b_j}{2}\big]/\binom{n}{2}}
#'   {\tfrac12\big[\sum_i\binom{a_i}{2}+\sum_j\binom{b_j}{2}\big] - \big[\sum_i\binom{a_i}{2}\sum_j\binom{b_j}{2}\big]/\binom{n}{2}}}
#' where \eqn{n_{ij}} is the contingency table with margins \eqn{a_i, b_j}.
#' ARI is 1 for identical partitions and has expectation 0 under random
#' labelling.
#'
#' @param x,y Vectors of cluster labels of equal length.
#' @return The adjusted Rand index.
#' @examples
#' adjusted_rand_index(c(1, 1, 2, 2), c("a", "a", "b", "b"))
adjusted_rand_index <- function(x, y) {
  tab <- table(x, y)
  c2 <- function(v) sum(v * (v - 1) / 2)
  s_ij <- c2(tab); s_a <- c2(rowSums(tab)); s_b <- c2(colSums(tab))
  n2 <- sum(tab) * (sum(tab) - 1) / 2
  expected <- s_a * s_b / n2
  (s_ij - expected) / (0.5 * (s_a + s_b) - expected)
}

#' Map each topic to the true aspect it most often coincides with
#'
#' @param dom Output of [dominant_topics()].
#' @param tweets Tweets with `tweet_id` and `aspect_true`.
#' @return A list with the contingency `table`, `mapping` (topic -> aspect),
#'   `purity` and `ari`.
topic_aspect_agreement <- function(dom, tweets) {
  j <- dplyr::inner_join(dom, dplyr::select(tweets, "tweet_id", "aspect_true"), by = "tweet_id")
  tab <- table(topic = j$topic, aspect = j$aspect_true)
  mapping <- tibble::tibble(topic = as.integer(rownames(tab)),
                            aspect = colnames(tab)[apply(tab, 1, which.max)],
                            share = apply(tab, 1, max) / rowSums(tab))
  list(table = tab, mapping = mapping,
       purity = sum(apply(tab, 1, max)) / sum(tab),
       ari = adjusted_rand_index(j$topic, j$aspect_true))
}
