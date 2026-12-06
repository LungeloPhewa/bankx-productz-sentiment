#' Neural network sentiment classifiers (keras3)
#'
#' Sequence models from the neural-network lectures: a learned embedding
#' layer followed by (i) global average pooling and a dense layer, (ii) a 1D
#' convolution with global max pooling, or (iii) a bidirectional LSTM. Token
#' sequences keep stop words, because word order and function words
#' ("not", "but") are exactly what sequence models can exploit.
#'
#' Reproducibility: the seed is set through `keras3::set_random_seed()`, which
#' seeds R, Python, NumPy and TensorFlow; TensorFlow is asked for
#' deterministic kernels and a single thread (see [configure_tensorflow()]).
#'
#' @keywords internal
NULL

#' Configure TensorFlow for reproducible CPU execution
#'
#' Must be called *before* TensorFlow is initialised in the session. Sets
#' environment variables requesting deterministic operations and a single
#' thread for intra- and inter-op parallelism, and silences info logging.
#'
#' @return Invisibly `TRUE`.
configure_tensorflow <- function() {
  Sys.setenv(TF_DETERMINISTIC_OPS = "1", TF_CUDNN_DETERMINISTIC = "1",
             TF_NUM_INTRAOP_THREADS = "1", TF_NUM_INTEROP_THREADS = "1",
             TF_CPP_MIN_LOG_LEVEL = "2", TF_ENABLE_ONEDNN_OPTS = "0",
             CUDA_VISIBLE_DEVICES = "")
  invisible(TRUE)
}

#' Build an integer vocabulary from training sequences
#'
#' Index 0 is reserved for padding and index 1 for out-of-vocabulary tokens;
#' terms seen at least `min_count` times in training get indices 2, 3, ...
#'
#' @param tokens_train Tidy tokens (`tweet_id`, `position`, `word`) of the
#'   training tweets.
#' @param min_count Minimum training frequency.
#' @return Named integer vector mapping words to indices.
build_index <- function(tokens_train, min_count = 2L) {
  keep <- tokens_train |>
    dplyr::count(.data$word, sort = TRUE) |>
    dplyr::filter(.data$n >= min_count) |>
    dplyr::pull(.data$word)
  stats::setNames(seq_along(keep) + 1L, keep)
}

#' Convert tweets to padded integer sequences
#'
#' Sequences are truncated or right-padded with zeros to length `maxlen`.
#'
#' @param tokens Tidy tokens for the tweets to encode.
#' @param ids Tweet ids in the desired row order.
#' @param index Output of [build_index()].
#' @param maxlen Sequence length.
#' @return Integer matrix with `length(ids)` rows and `maxlen` columns.
encode_sequences <- function(tokens, ids, index, maxlen = 30L) {
  tok <- tokens |>
    dplyr::filter(.data$tweet_id %in% ids) |>
    dplyr::arrange(.data$tweet_id, .data$position)
  seqs <- split(tok$word, factor(tok$tweet_id, levels = ids))
  M <- matrix(0L, nrow = length(ids), ncol = maxlen)
  for (i in seq_along(seqs)) {
    w <- seqs[[i]]
    if (length(w) == 0) next
    v <- unname(index[w]); v[is.na(v)] <- 1L
    v <- utils::head(v, maxlen)
    M[i, seq_along(v)] <- v
  }
  M
}

#' Define a keras sequence classifier
#'
#' @param arch One of `"embed_pool"`, `"cnn"`, `"bilstm"`.
#' @param vocab_size Size of the index including padding and OOV.
#' @param maxlen Sequence length.
#' @param embed_dim Embedding dimension \eqn{d}.
#' @param n_classes Number of output classes.
#' @return An uncompiled keras model.
build_sequence_model <- function(arch = c("embed_pool", "cnn", "bilstm"),
                                 vocab_size, maxlen = 30L, embed_dim = 32L,
                                 n_classes = 3L) {
  arch <- match.arg(arch)
  inp <- keras3::keras_input(shape = c(maxlen), dtype = "int32")
  emb <- keras3::layer_embedding(inp, input_dim = vocab_size, output_dim = embed_dim,
                                 mask_zero = arch == "bilstm")
  h <- switch(arch,
              embed_pool = emb |>
                keras3::layer_global_average_pooling_1d() |>
                keras3::layer_dense(32, activation = "relu"),
              cnn = emb |>
                keras3::layer_conv_1d(filters = 64, kernel_size = 3, activation = "relu") |>
                keras3::layer_global_max_pooling_1d(),
              bilstm = emb |>
                keras3::layer_bidirectional(keras3::layer_lstm(units = 32)))
  out <- h |>
    keras3::layer_dropout(0.4) |>
    keras3::layer_dense(n_classes, activation = "softmax")
  keras3::keras_model(inp, out)
}

#' Train and evaluate one neural architecture
#'
#' Minimises categorical cross-entropy
#' \eqn{-\frac1N\sum_d\sum_c y_{dc}\log\hat p_{dc}} with Adam, using early
#' stopping on the validation loss (patience 4, best weights restored).
#'
#' @param arch Architecture name (see [build_sequence_model()]).
#' @param data Output of [prepare_sequences()].
#' @param epochs Maximum number of epochs.
#' @param seed Integer seed.
#' @param model_dir Directory in which to save the fitted model.
#' @return A list with `history` (tibble), `valid` and `test` metrics,
#'   `test_proba`, `n_params` and `model_path`.
train_sequence_model <- function(arch, data, epochs = 40L, seed = task_seed("keras"),
                                 model_dir = "outputs/models") {
  configure_tensorflow()
  keras3::set_random_seed(seed)
  model <- build_sequence_model(arch, vocab_size = data$vocab_size, maxlen = data$maxlen)
  model |> keras3::compile(optimizer = keras3::optimizer_adam(learning_rate = 1e-3),
                           loss = "sparse_categorical_crossentropy",
                           metrics = "accuracy")
  cb <- list(keras3::callback_early_stopping(monitor = "val_loss", patience = 4L,
                                             restore_best_weights = TRUE))
  hist <- model |> keras3::fit(
    data$x$train, data$y$train,
    validation_data = list(data$x$valid, data$y$valid),
    epochs = epochs, batch_size = 32L, callbacks = cb, verbose = 0, shuffle = TRUE
  )
  classes <- SENTIMENT_LEVELS
  pr <- function(x) {
    P <- stats::predict(model, x, verbose = 0)
    colnames(P) <- classes
    P
  }
  dir.create(model_dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(model_dir, paste0("nn_", arch, ".keras"))
  keras3::save_model(model, path, overwrite = TRUE)
  P_test <- pr(data$x$test)
  list(
    arch = arch,
    history = tibble::as_tibble(as.data.frame(hist)),
    n_params = model$count_params(),
    valid = evaluate_proba(pr(data$x$valid), factor(classes[data$y$valid + 1L], levels = classes)),
    test = evaluate_proba(P_test, factor(classes[data$y$test + 1L], levels = classes)),
    test_truth = evaluate_proba(P_test, data$truth_test),
    test_proba = P_test,
    model_path = path
  )
}

#' Prepare padded sequences and integer labels for train/valid/test
#'
#' @param tweets Labelled tweets with `split`, `label`, `sentiment_true`.
#' @param maxlen Sequence length.
#' @return A list with `x`, `y` (0-based integer labels), `index`,
#'   `vocab_size`, `maxlen`, `ids`, `truth_test`.
prepare_sequences <- function(tweets, maxlen = 30L) {
  tok <- tokenise_tweets(tweets, remove_stop = FALSE, normalise = TRUE)
  ids <- split(tweets$tweet_id, tweets$split)
  index <- build_index(dplyr::filter(tok, .data$tweet_id %in% ids$train))
  x <- lapply(ids, function(d) encode_sequences(tok, d, index, maxlen))
  y <- lapply(ids, function(d) as.integer(tweets$label[match(d, tweets$tweet_id)]) - 1L)
  list(x = x, y = y, index = index, vocab_size = length(index) + 2L,
       maxlen = maxlen, ids = ids,
       truth_test = tweets$sentiment_true[match(ids$test, tweets$tweet_id)])
}

#' Train all architectures and collect results
#'
#' @param tweets Labelled tweets with `split`.
#' @param archs Character vector of architectures.
#' @return A list with `models` (named list of results from
#'   [train_sequence_model()]), the token `index` and `maxlen`, which are
#'   needed to encode new tweets for deployment.
run_neural_models <- function(tweets, archs = c("embed_pool", "cnn", "bilstm")) {
  data <- prepare_sequences(tweets)
  res <- lapply(archs, train_sequence_model, data = data)
  names(res) <- archs
  list(models = res, index = data$index, maxlen = data$maxlen)
}

#' Score new tweets with a saved keras model
#'
#' @param model_path Path to a `.keras` file written by [train_sequence_model()].
#' @param tweets Tweets with `tweet_id` and `text`.
#' @param index Token index used in training.
#' @param maxlen Sequence length used in training.
#' @return Probability matrix with one row per tweet (in input order).
predict_sequences <- function(model_path, tweets, index, maxlen) {
  configure_tensorflow()
  model <- keras3::load_model(model_path)
  tok <- tokenise_tweets(tweets, remove_stop = FALSE, normalise = TRUE)
  X <- encode_sequences(tok, tweets$tweet_id, index, maxlen)
  P <- stats::predict(model, X, verbose = 0)
  colnames(P) <- SENTIMENT_LEVELS
  rownames(P) <- tweets$tweet_id
  P
}
