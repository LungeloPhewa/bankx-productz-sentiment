#' Vector-space representations: bag-of-words and TF-IDF
#'
#' Builds document-term matrices (DTMs) in three representations used by
#' Kazmaier and van Vuuren (2020): Bernoulli (presence), multinomial (counts)
#' and TF-IDF, for unigrams or unigrams plus bigrams. The vocabulary and the
#' IDF weights are estimated on the *training* documents only, so no
#' information from validation or test documents leaks into the features.
#'
#' @keywords internal
NULL

#' Stratified train/validation/test split of the labelled tweets
#'
#' Splits within each annotated class so that class proportions are
#' (approximately) preserved in every part.
#'
#' @param labelled Tibble of labelled tweets (column `label`).
#' @param props Proportions for train, validation and test.
#' @param seed Integer seed.
#' @return The input with an added factor column `split`.
split_labelled <- function(labelled, props = c(train = 0.6, valid = 0.2, test = 0.2),
                           seed = task_seed("split")) {
  stopifnot(abs(sum(props) - 1) < 1e-8)
  set_rng(seed)
  labelled |>
    dplyr::group_by(.data$label) |>
    dplyr::mutate(u = stats::runif(dplyr::n()),
                  r = rank(.data$u) / dplyr::n(),
                  split = dplyr::case_when(.data$r <= props[["train"]] ~ "train",
                                           .data$r <= props[["train"]] + props[["valid"]] ~ "valid",
                                           TRUE ~ "test")) |>
    dplyr::ungroup() |>
    dplyr::select(-"u", -"r") |>
    dplyr::mutate(split = factor(.data$split, levels = c("train", "valid", "test")))
}

#' Add bigram tokens to a tidy token table
#'
#' Bigrams are formed from consecutive *retained* tokens (after amended
#' stop-word removal), so negated phrases such as `not_happy` are kept.
#'
#' @param tidy Tidy tokens with `tweet_id`, `position`, `word`.
#' @return Tidy table containing unigrams and bigrams (joined by `_`).
add_bigrams <- function(tidy) {
  bi <- tidy |>
    dplyr::group_by(.data$tweet_id) |>
    dplyr::arrange(.data$position, .by_group = TRUE) |>
    dplyr::mutate(word = paste(.data$word, dplyr::lead(.data$word), sep = "_")) |>
    dplyr::filter(!is.na(dplyr::lead(.data$position))) |>
    dplyr::ungroup()
  dplyr::bind_rows(tidy, bi)
}

#' Select a vocabulary from training documents
#'
#' Keeps terms with document frequency at least `min_df` and then the `k`
#' terms with the highest document frequency.
#'
#' @param tidy_train Tidy tokens of training documents.
#' @param k Maximum vocabulary size.
#' @param min_df Minimum document frequency.
#' @return Character vector of terms.
select_vocabulary <- function(tidy_train, k = 500L, min_df = 3L) {
  tidy_train |>
    dplyr::distinct(.data$tweet_id, .data$word) |>
    dplyr::count(.data$word, name = "df") |>
    dplyr::filter(.data$df >= min_df) |>
    dplyr::slice_max(.data$df, n = k, with_ties = FALSE) |>
    dplyr::pull(.data$word)
}

#' Sparse count matrix for a fixed vocabulary
#'
#' @param tidy Tidy tokens.
#' @param doc_ids Character vector of document ids (row order).
#' @param vocab Character vector of terms (column order).
#' @return A `dgCMatrix` with `length(doc_ids)` rows and `length(vocab)` columns.
count_matrix <- function(tidy, doc_ids, vocab) {
  cnt <- tidy |>
    dplyr::filter(.data$word %in% vocab, .data$tweet_id %in% doc_ids) |>
    dplyr::count(.data$tweet_id, .data$word)
  Matrix::sparseMatrix(i = match(cnt$tweet_id, doc_ids),
                       j = match(cnt$word, vocab),
                       x = cnt$n,
                       dims = c(length(doc_ids), length(vocab)),
                       dimnames = list(doc_ids, vocab))
}

#' Inverse document frequencies from a training count matrix
#'
#' \deqn{\mathrm{idf}_j = \ln\frac{N}{\mathrm{df}_j}} with `df` floored at 1.
#'
#' @param X Training count matrix.
#' @return Numeric vector of IDF weights.
idf_weights <- function(X) {
  df <- Matrix::colSums(X > 0)
  log(nrow(X) / pmax(df, 1))
}

#' Transform a count matrix into a representation
#'
#' * `bernoulli`: \eqn{x_{dj} = 1\{n_{dj} > 0\}}
#' * `count`: \eqn{x_{dj} = n_{dj}}
#' * `tfidf`: \eqn{x_{dj} = (n_{dj}/L_d)\,\mathrm{idf}_j}
#'
#' @param X Count matrix.
#' @param representation One of `"bernoulli"`, `"count"`, `"tfidf"`.
#' @param idf IDF weights from the training data (needed for `tfidf`).
#' @return Transformed sparse matrix.
represent <- function(X, representation = c("bernoulli", "count", "tfidf"), idf = NULL) {
  representation <- match.arg(representation)
  switch(representation,
         bernoulli = { B <- X; B@x <- rep(1, length(B@x)); B },
         count = X,
         tfidf = {
           L <- pmax(Matrix::rowSums(X), 1)
           W <- Matrix::Diagonal(x = 1 / L) %*% X %*% Matrix::Diagonal(x = idf)
           W <- methods::as(W, "CsparseMatrix")
           dimnames(W) <- dimnames(X)
           W
         })
}

#' Build all feature matrices for one (n-gram, representation) setting
#'
#' @param tidy Tidy unigram tokens for all labelled documents.
#' @param splits Tibble with `tweet_id`, `label`, `split`.
#' @param ngram `"uni"` or `"unibi"`.
#' @param representation Representation passed to [represent()].
#' @param k Vocabulary size.
#' @return A list with `X` (named list of train/valid/test matrices),
#'   `y` (named list of factors), `vocab` and `idf`.
build_features <- function(tidy, splits, ngram = c("uni", "unibi"),
                           representation = "count", k = 500L) {
  ngram <- match.arg(ngram)
  toks <- if (ngram == "unibi") add_bigrams(tidy) else tidy
  ids <- split(splits$tweet_id, splits$split)
  vocab <- select_vocabulary(dplyr::filter(toks, .data$tweet_id %in% ids$train), k = k)
  counts <- lapply(ids, function(d) count_matrix(toks, d, vocab))
  idf <- idf_weights(counts$train)
  X <- lapply(counts, represent, representation = representation, idf = idf)
  y <- lapply(ids, function(d) splits$label[match(d, splits$tweet_id)])
  list(X = X, y = y, vocab = vocab, idf = idf, ngram = ngram,
       representation = representation)
}
