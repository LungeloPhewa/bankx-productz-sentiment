# _targets.R ---------------------------------------------------------------
# The analysis pipeline: the single route from the input CSV to every result
# used in the report. Run with `targets::tar_make()` (or `make pipeline`).
# Each target is a function call to a documented function in R/.
# targets records the dependency graph and skips targets whose code and
# upstream data are unchanged.

library(targets)

tar_option_set(
  packages = c("dplyr", "tidyr", "stringr", "tibble", "purrr", "ggplot2", "Matrix"),
  seed = 20250201L,          # per-target seeds derived from this value
  format = "rds",
  memory = "transient",
  garbage_collection = TRUE
)

# reticulate must find the Python environment with TensorFlow/Keras.
# Docker sets RETICULATE_PYTHON; locally, set it in ~/.Renviron if needed.
tar_source("R")

list(
  # ---- Data -------------------------------------------------------------
  tar_target(corpus_file, "data/raw/bankx_productz_tweets.csv", format = "file"),
  tar_target(corpus, read_corpus(corpus_file)),
  tar_target(tokens, tokenise_tweets(corpus)),

  # ---- Exploration ------------------------------------------------------
  tar_target(vocab_reduction, vocabulary_reduction(corpus)),
  tar_target(zipf, zipf_table(tokens)),
  tar_target(zipf_fit, fit_zipf(zipf)),
  tar_target(bigrams, extract_ngrams(corpus, n = 2L) |> dplyr::count(ngram, sort = TRUE)),
  tar_target(log_odds_sentiment,
             weighted_log_odds(tokens, dplyr::filter(corpus, labelled) |>
                                 dplyr::mutate(label = as.character(label)), "label")),

  # ---- Labelled data and splits ----------------------------------------
  tar_target(labelled, split_labelled(dplyr::filter(corpus, labelled))),
  tar_target(tokens_labelled, dplyr::filter(tokens, tweet_id %in% labelled$tweet_id)),

  # ---- Lexicon methods --------------------------------------------------
  tar_target(lexicon_eval_valid,
             evaluate_lexicons(dplyr::filter(labelled, split == "valid"), taus = c(0, 1))),
  tar_target(lexicon_eval_test,
             evaluate_lexicons(dplyr::filter(labelled, split == "test"), taus = c(0, 1))),
  tar_target(lexicon_all,
             lexicon_scores(corpus, build_lexicon(TRUE), negation = TRUE) |>
               dplyr::mutate(sentiment_lex = classify_score(score, 0))),

  # ---- Bag-of-words models ---------------------------------------------
  tar_target(bow_experiments, run_experiments(tokens_labelled, labelled, k = 500L)),
  tar_target(bow_best, dplyr::slice_max(bow_experiments, macro_f1, n = 1, with_ties = FALSE)),
  tar_target(bow_final, fit_final_bow(tokens, labelled, bow_best, k = 500L)),

  # ---- Neural networks --------------------------------------------------
  tar_target(nn, run_neural_models(labelled)),

  # ---- Comparison and deployment ---------------------------------------
  tar_target(model_comparison, compare_models(lexicon_eval_test, bow_final, nn)),
  tar_target(deployed, deploy_best_model(corpus, tokens, bow_experiments, bow_final, nn)),

  # ---- Topics -----------------------------------------------------------
  tar_target(topic_dtm, build_topic_dtm(tokens)),
  tar_target(lda_cv, cv_perplexity(topic_dtm, ks = 2:10, folds = 5L)),
  tar_target(lda_perplexity, summarise_perplexity(lda_cv)),
  tar_target(lda_k, select_k_bic(topic_dtm, ks = 3:12)),
  tar_target(lda_fit, fit_lda(topic_dtm, lda_k$k)),
  tar_target(mou_fit, fit_mixture_unigrams(dtm_to_sparse(topic_dtm), K = lda_k$k)),
  tar_target(lda_terms, topic_relevance(lda_fit, topic_dtm, lambda = 0.6, n = 10L)),
  tar_target(lda_dominant, dominant_topics(lda_fit)),
  tar_target(topic_agreement_lda, topic_aspect_agreement(lda_dominant, corpus)),
  tar_target(topic_terms, mou_relevance(mou_fit, topic_dtm, lambda = 0.6, n = 10L)),
  tar_target(topic_names, name_topics(topic_terms)),
  tar_target(topic_dominant, mou_dominant(mou_fit)),
  tar_target(topic_agreement_mou, topic_aspect_agreement(topic_dominant, corpus)),

  # ---- Insights ---------------------------------------------------------
  tar_target(analysis, assemble_analysis(corpus, dplyr::select(deployed$predictions, tweet_id, sentiment_pred),
                                         topic_dominant, topic_names)),
  tar_target(its_app, interrupted_time_series(analysis, group = "app")),
  tar_target(drivers, sentiment_drivers(analysis)),
  tar_target(engagement, engagement_model(analysis)),
  tar_target(priority, priority_matrix(analysis)),
  tar_target(channel_or, channel_odds_ratio(analysis)),

  # ---- Reproducibility --------------------------------------------------
  tar_target(code_files, c(list.files("R", full.names = TRUE), "_targets.R"), format = "file"),
  tar_target(repro, reproducibility_checks(corpus_file, bow_final, code_files)),
  tar_target(versions, software_versions())
)
