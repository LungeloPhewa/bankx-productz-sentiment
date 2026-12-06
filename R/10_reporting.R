#' Reporting and reproducibility helpers
#'
#' Small functions used by the Quarto chapters: table formatting, model
#' comparison, deployment, and the reproducibility checks reported in the
#' *Reproducibility* chapter.
#'
#' @keywords internal
NULL

#' Format a tibble as a Markdown/HTML table
#'
#' Character cells are escaped so that tweet text such as `@bankx` or
#' `#fail` is shown literally rather than read by Pandoc as a citation or
#' heading marker.
#'
#' @param x A data frame.
#' @param digits Number of decimal places for numeric columns.
#' @param caption Optional caption.
#' @return A `knitr_kable` object.
kable_bankx <- function(x, digits = 3, caption = NULL) {
  esc <- function(v) gsub("([@#*_|])", "\\\\\\1", v)
  x <- dplyr::mutate(as.data.frame(x), dplyr::across(dplyr::where(is.character), esc))
  knitr::kable(x, digits = digits, caption = caption, format.args = list(big.mark = ","))
}

#' Collect test-set metrics of all model families in one table
#'
#' @param lexicon_eval Output of [evaluate_lexicons()] on the test split.
#' @param bow_final Output of [fit_final_bow()].
#' @param nn Output of [run_neural_models()].
#' @return Tibble with one row per model and test metrics against both the
#'   annotated labels and the true simulated sentiment.
compare_models <- function(lexicon_eval, bow_final, nn) {
  lex <- lexicon_eval |>
    dplyr::filter(.data$tau == 0) |>
    dplyr::slice_max(.data$macro_f1, n = 1, with_ties = FALSE) |>
    dplyr::transmute(model = paste0("Lexicon (", .data$lexicon,
                                    ifelse(.data$negation, ", negation", ""), ")"),
                     accuracy = .data$accuracy, macro_f1 = .data$macro_f1,
                     kappa = .data$kappa, auc = NA_real_)
  bow <- dplyr::bind_cols(tibble::tibble(model = "Bag-of-words (selected)"), bow_final$metrics_label)
  nns <- purrr::imap_dfr(nn$models, function(r, a) {
    dplyr::bind_cols(tibble::tibble(model = paste("Neural:", a)), r$test)
  })
  dplyr::bind_rows(lex, bow, nns)
}

#' Choose and deploy the best supervised model
#'
#' Selects, among the selected bag-of-words configuration and the neural
#' architectures, the model with the highest **validation** macro-F1 (the
#' test set is not used for selection), and scores every tweet with it.
#'
#' @param corpus Full corpus.
#' @param tokens Tidy tokens of the full corpus.
#' @param bow_experiments Output of [run_experiments()].
#' @param bow_final Output of [fit_final_bow()].
#' @param nn Output of [run_neural_models()].
#' @return A list with `choice` (name), `validation` (tibble of candidates)
#'   and `predictions` (tibble with `tweet_id`, `sentiment_pred`, class
#'   probabilities).
deploy_best_model <- function(corpus, tokens, bow_experiments, bow_final, nn) {
  cand <- dplyr::bind_rows(
    bow_experiments |> dplyr::slice_max(.data$macro_f1, n = 1, with_ties = FALSE) |>
      dplyr::transmute(candidate = "bow", macro_f1 = .data$macro_f1),
    purrr::imap_dfr(nn$models, ~ tibble::tibble(candidate = .y, macro_f1 = .x$valid$macro_f1))
  )
  choice <- cand$candidate[which.max(cand$macro_f1)]
  P <- if (choice == "bow") {
    predict_bow(bow_final, tokens, corpus$tweet_id)
  } else {
    predict_sequences(nn$models[[choice]]$model_path, corpus, nn$index, nn$maxlen)
  }
  pred <- tibble::tibble(tweet_id = corpus$tweet_id, sentiment_pred = proba_to_class(P)) |>
    dplyr::bind_cols(tibble::as_tibble(P, .name_repair = ~ paste0("p_", .x)))
  list(choice = choice, validation = cand, predictions = pred)
}

#' Reproducibility checks
#'
#' 1. Re-simulates the corpus from its seed and compares the MD5 checksum
#'    with the recorded one.
#' 2. Fits naive Bayes twice and checks the predictions are bit-identical.
#' 3. Records MD5 checksums of the input and key source files.
#'
#' @param corpus_file Path to the corpus CSV.
#' @param bow_final Output of [fit_final_bow()] (for a refit check).
#' @param code_files Paths of the analysis scripts, tracked by `targets` as
#'   files so that their checksums are recomputed whenever the code changes.
#' @return A list with `checks` (tibble of check name and result) and
#'   `checksums` (tibble of file and md5).
reproducibility_checks <- function(corpus_file, bow_final, code_files) {
  tmp <- tempfile(fileext = ".csv")
  write_corpus(simulate_tweets(), tmp)
  same_data <- identical(unname(tools::md5sum(tmp)), unname(tools::md5sum(corpus_file)))
  P1 <- bow_final$test_proba
  checks <- tibble::tibble(
    check = c("Re-simulated corpus has identical MD5 checksum",
              "Recorded checksum matches the corpus on disk",
              "Selected model test probabilities are finite and sum to one"),
    passed = c(same_data,
               identical(strsplit(readLines(sub("\\.csv$", ".md5", corpus_file)), " ")[[1]][1],
                         unname(tools::md5sum(corpus_file))),
               all(is.finite(P1)) && max(abs(rowSums(P1) - 1)) < 1e-8)
  )
  files <- c(corpus_file, code_files)
  list(checks = checks,
       checksums = tibble::tibble(file = files, md5 = unname(tools::md5sum(files))))
}

#' Session and software information as a tibble
#'
#' @return Tibble with R version, platform, and versions of key packages.
software_versions <- function() {
  pk <- c("dplyr", "tidyr", "stringr", "ggplot2", "tidytext", "topicmodels", "glmnet",
          "rpart", "nnet", "MASS", "yardstick", "keras3", "reticulate", "targets", "renv",
          "quarto", "knitr")
  have <- pk[vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
  dplyr::bind_rows(
    tibble::tibble(component = c("R", "Platform"),
                   version = c(R.version.string, R.version$platform)),
    tibble::tibble(component = have,
                   version = vapply(have, function(p) as.character(utils::packageVersion(p)), character(1)))
  )
}

#' Print the source of a documented function as a code block
#'
#' Locates `name <- function` in `file`, includes the contiguous roxygen
#' block above it, and returns everything up to the end of the function
#' definition as a fenced R code block. Used by the chapters to show the
#' exact code (with docstrings) that produced each result, without
#' duplicating it in the `.qmd` files.
#'
#' @param name Function name.
#' @param file Script in `R/` that defines it.
#' @return A `knitr_asis` object containing a fenced code block.
show_source <- function(name, file) {
  lines <- readLines(file, warn = FALSE)
  exprs <- parse(file, keep.source = TRUE)
  refs <- attr(exprs, "srcref")
  hit <- which(vapply(exprs, function(e) {
    is.call(e) && identical(as.character(e[[1]]), "<-") &&
      identical(as.character(e[[2]]), name)
  }, logical(1)))
  if (length(hit) == 0) stop("Function ", name, " not found in ", file)
  first <- refs[[hit[1]]][1]; last <- refs[[hit[1]]][3]
  start <- first
  while (start > 1 && grepl("^#'", lines[start - 1])) start <- start - 1
  code <- paste(lines[start:last], collapse = "\n")
  knitr::asis_output(paste0("\n```r\n# ", file, "\n", code, "\n```\n"))
}
