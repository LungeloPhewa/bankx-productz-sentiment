#' Lexicon-based sentiment analysis
#'
#' Dictionary methods from the lecture notes: join tokens to a sentiment
#' lexicon, reverse polarity after negation words, aggregate to a document
#' score and classify with a neutral band. Also contains the classification
#' metrics used throughout the project.
#'
#' @keywords internal
NULL

#' Banking-domain lexicon
#'
#' Words whose polarity in a banking context is not captured (or is captured
#' wrongly) by a general-purpose lexicon, e.g. "declined" or "crash", and
#' terms that are neutral in banking but polar in general English
#' (e.g. "charge"). Weights are on the same +1/-1 scale as Bing.
#'
#' @return Tibble with `word` and `value`.
domain_lexicon <- function() {
  tibble::tibble(
    word = c("declined", "crash", "crashes", "crashing", "locked", "fraudsters",
             "scam", "bounced", "deducted", "missing", "useless", "unusable",
             "robbery", "hidden", "rude", "blocked", "fix", "waived", "waiver",
             "smooth", "instant", "convenient", "reassuring", "safe", "worth",
             "recommend", "emo_angry", "emo_love", "emo_clap", "#fail",
             "#bankxfail", "#happycustomer", "smh", "chuffed", "laggy"),
    value = c(-1, -1, -1, -1, -1, -1,
              -1, -1, -1, -1, -1, -1,
              -1, -1, -1, -1, 0, 1, 1,
              1, 1, 1, 1, 1, 1,
              1, -1, 1, 1, -1,
              -1, 1, -1, 1, -1)
  )
}

#' Combined lexicon: Bing overridden by the domain lexicon
#'
#' Bing labels are mapped to +1 / -1. Where a word appears in both, the domain
#' value wins. Words with value 0 are dropped.
#'
#' @param use_domain Whether to add the domain lexicon.
#' @return Tibble with unique `word` and numeric `value`.
build_lexicon <- function(use_domain = TRUE) {
  bing <- tidytext::get_sentiments("bing") |>
    dplyr::transmute(.data$word, value = ifelse(.data$sentiment == "positive", 1, -1)) |>
    dplyr::distinct(.data$word, .keep_all = TRUE)
  if (!use_domain) return(bing)
  dom <- domain_lexicon()
  dplyr::bind_rows(dom, dplyr::filter(bing, !.data$word %in% dom$word)) |>
    dplyr::filter(.data$value != 0)
}

#' Flag tokens preceded by a negator within a window
#'
#' \eqn{\nu_i = 1} if any of \eqn{\text{is\_neg}_{i-1}, \dots,
#' \text{is\_neg}_{i-w}} is true.
#'
#' @param is_neg Logical vector (one document, in word order).
#' @param window Window length \eqn{w}.
#' @return Logical vector of the same length.
#' @examples
#' negation_flags(c(TRUE, FALSE, FALSE, FALSE), 2)
negation_flags <- function(is_neg, window = 2L) {
  n <- length(is_neg)
  out <- logical(n)
  for (k in seq_len(window)) {
    if (k < n) out[(k + 1):n] <- out[(k + 1):n] | is_neg[1:(n - k)]
  }
  out
}

#' Score tweets with a lexicon, optionally handling negation
#'
#' For token \eqn{w_{di}} at position \eqn{i} in document \eqn{d},
#' with lexicon value \eqn{v(w)} and negation indicator
#' \eqn{\nu_{di} = 1} if any of the previous `window` tokens is a negator,
#' the document score is
#' \deqn{S_d = \sum_i (-1)^{\nu_{di}} v(w_{di}),}
#' and the length-normalised score is \eqn{\tilde S_d = S_d / L_d}.
#'
#' Positions must be computed *before* stop-word removal so the window refers
#' to the original word order; therefore this function tokenises internally
#' without removing stop words.
#'
#' @param tweets Tweet tibble with `tweet_id` and `text`.
#' @param lexicon Output of [build_lexicon()].
#' @param negation Whether to reverse polarity after negators.
#' @param window Number of preceding tokens searched for a negator.
#' @return Tibble with `tweet_id`, `score`, `n_tokens`, `n_matched`,
#'   `norm_score`.
lexicon_scores <- function(tweets, lexicon, negation = TRUE, window = 2L) {
  tok <- tokenise_tweets(tweets, remove_stop = FALSE, normalise = TRUE)
  tok <- tok |>
    dplyr::group_by(.data$tweet_id) |>
    dplyr::arrange(.data$position, .by_group = TRUE) |>
    dplyr::mutate(negated = if (negation) negation_flags(.data$word %in% NEGATORS, window) else FALSE) |>
    dplyr::ungroup()
  scored <- tok |>
    dplyr::left_join(lexicon, by = "word") |>
    dplyr::mutate(value = ifelse(is.na(.data$value), 0, .data$value),
                  value = ifelse(.data$negated, -.data$value, .data$value))
  scored |>
    dplyr::group_by(.data$tweet_id) |>
    dplyr::summarise(score = sum(.data$value),
                     n_tokens = dplyr::n(),
                     n_matched = sum(.data$value != 0),
                     .groups = "drop") |>
    dplyr::mutate(norm_score = .data$score / .data$n_tokens) |>
    dplyr::right_join(dplyr::select(tweets, "tweet_id"), by = "tweet_id") |>
    dplyr::mutate(dplyr::across(c("score", "n_tokens", "n_matched", "norm_score"),
                                ~ ifelse(is.na(.x), 0, .x)))
}

#' Classify a score with a neutral band
#'
#' \deqn{\hat y = \text{negative if } S < -\tau,\ \text{positive if } S > \tau,
#'   \text{ neutral otherwise.}}
#'
#' @param score Numeric scores.
#' @param tau Half-width of the neutral band (non-negative).
#' @return Factor with levels [SENTIMENT_LEVELS].
classify_score <- function(score, tau = 0) {
  out <- ifelse(score > tau, "positive", ifelse(score < -tau, "negative", "neutral"))
  factor(out, levels = SENTIMENT_LEVELS)
}

#' Multiclass classification metrics
#'
#' Computes accuracy, per-class precision/recall/F1, macro-F1 and Cohen's
#' kappa from the confusion matrix \eqn{C_{jk}} = number of documents with
#' truth \eqn{j} predicted as \eqn{k}.
#'
#' @param truth Factor of true classes.
#' @param estimate Factor of predicted classes (same levels).
#' @return A list with `confusion` (matrix), `by_class` (tibble) and
#'   `overall` (tibble with accuracy, macro_f1, kappa).
#' @examples
#' f <- factor(c("a", "b", "a"))
#' class_metrics(f, factor(c("a", "a", "a"), levels = levels(f)))
class_metrics <- function(truth, estimate) {
  stopifnot(length(truth) == length(estimate))
  lv <- levels(truth)
  estimate <- factor(as.character(estimate), levels = lv)
  cm <- table(truth = truth, estimate = estimate)
  tp <- diag(cm)
  precision <- tp / pmax(colSums(cm), 1)
  recall <- tp / pmax(rowSums(cm), 1)
  f1 <- ifelse(precision + recall > 0, 2 * precision * recall / (precision + recall), 0)
  n <- sum(cm)
  po <- sum(tp) / n
  pe <- sum(rowSums(cm) * colSums(cm)) / n^2
  list(
    confusion = cm,
    by_class = tibble::tibble(class = lv, precision = as.numeric(precision),
                              recall = as.numeric(recall), f1 = as.numeric(f1)),
    overall = tibble::tibble(accuracy = po, macro_f1 = mean(f1),
                             kappa = (po - pe) / (1 - pe))
  )
}

#' Evaluate lexicon variants on the annotated subset
#'
#' Compares Bing only, Bing + domain lexicon, each with and without negation
#' handling, over a grid of neutral-band widths.
#'
#' @param tweets Tweet tibble (labelled subset).
#' @param taus Neutral band half-widths to try.
#' @return Tibble with one row per (variant, tau) and metric columns.
evaluate_lexicons <- function(tweets, taus = c(0, 1)) {
  grid <- tidyr::expand_grid(domain = c(FALSE, TRUE), negation = c(FALSE, TRUE), tau = taus)
  purrr::pmap_dfr(grid, function(domain, negation, tau) {
    sc <- lexicon_scores(tweets, build_lexicon(domain), negation = negation)
    sc <- dplyr::left_join(dplyr::select(tweets, "tweet_id", "label"), sc, by = "tweet_id")
    m <- class_metrics(sc$label, classify_score(sc$score, tau))
    tibble::tibble(lexicon = ifelse(domain, "Bing + domain", "Bing"),
                   negation = negation, tau = tau) |>
      dplyr::bind_cols(m$overall)
  })
}

#' Daily net sentiment index
#'
#' \deqn{NSI_t = \frac{P_t - N_t}{P_t + N_t}} where \eqn{P_t} and \eqn{N_t} are
#' the numbers of positive and negative tweets on day \eqn{t}; values lie in
#' \eqn{[-1, 1]}.
#'
#' @param tweets Tibble with `date` and a predicted class column.
#' @param col Name of the sentiment column.
#' @return Tibble with `date`, `pos`, `neg`, `n`, `nsi`.
net_sentiment_index <- function(tweets, col = "sentiment_pred") {
  tweets |>
    dplyr::group_by(.data$date) |>
    dplyr::summarise(pos = sum(.data[[col]] == "positive"),
                     neg = sum(.data[[col]] == "negative"),
                     n = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(nsi = ifelse(.data$pos + .data$neg > 0,
                               (.data$pos - .data$neg) / (.data$pos + .data$neg), 0))
}
