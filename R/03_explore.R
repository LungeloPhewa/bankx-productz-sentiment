#' Exploratory text analysis
#'
#' Summaries of volume over time, word frequencies, distinctive words via the
#' weighted log-odds ratio with an informative Dirichlet prior (Monroe,
#' Colaresi and Quinn, 2008) and n-gram frequencies.
#'
#' @keywords internal
NULL

#' Daily tweet volume by a grouping variable
#'
#' @param tweets Tweet tibble with a `date` column.
#' @param group Name of a grouping column (string) or `NULL`.
#' @return Tibble with `date`, optional group, and `n`.
daily_volume <- function(tweets, group = NULL) {
  if (is.null(group)) return(dplyr::count(tweets, .data$date))
  dplyr::count(tweets, .data$date, .data[[group]])
}

#' Plot daily volume with product events
#'
#' @param tweets Tweet tibble.
#' @param events Event tibble (defaults to [PRODUCT_EVENTS]).
#' @return A ggplot.
plot_volume <- function(tweets, events = PRODUCT_EVENTS) {
  v <- daily_volume(tweets)
  ggplot2::ggplot(v, ggplot2::aes(.data$date, .data$n)) +
    ggplot2::geom_col(fill = "grey70", width = 1) +
    ggplot2::geom_smooth(method = "loess", span = 0.15, se = FALSE,
                         colour = "black", linewidth = 0.6, formula = y ~ x) +
    ggplot2::geom_vline(data = events, ggplot2::aes(xintercept = .data$start),
                        linetype = "dashed", colour = "#2E86C1") +
    ggplot2::geom_text(data = events, ggplot2::aes(x = .data$start, y = Inf, label = .data$event),
                       angle = 90, hjust = 1.05, vjust = -0.4, size = 3, colour = "#2E86C1") +
    ggplot2::labs(x = NULL, y = "Tweets per day") +
    theme_bankx()
}

#' Relative word frequencies within groups
#'
#' Computes `n_wg / sum_w n_wg` for each word `w` in group `g`, so groups of
#' different sizes are comparable.
#'
#' @param tidy Tidy tokens with `tweet_id`, `word`.
#' @param tweets Tweet tibble supplying the grouping column.
#' @param group Grouping column name.
#' @return Tibble with `group`, `word`, `n`, `prop`.
relative_frequencies <- function(tidy, tweets, group) {
  tidy |>
    dplyr::inner_join(dplyr::select(tweets, "tweet_id", group = dplyr::all_of(group)),
                      by = "tweet_id") |>
    dplyr::count(.data$group, .data$word) |>
    dplyr::group_by(.data$group) |>
    dplyr::mutate(prop = .data$n / sum(.data$n)) |>
    dplyr::ungroup()
}

#' Weighted log-odds ratios with an informative Dirichlet prior
#'
#' For each group `g` against all other groups, computes
#' \deqn{\hat\delta_w = \log\frac{y_{wg}+\alpha_w}{n_g+\alpha_0-y_{wg}-\alpha_w}
#'   - \log\frac{y_{w,-g}+\alpha_w}{n_{-g}+\alpha_0-y_{w,-g}-\alpha_w},}
#' with prior counts \eqn{\alpha_w = \alpha_0 \hat\pi_w} proportional to corpus
#' frequencies, approximate variance
#' \eqn{\sigma^2_w \approx 1/(y_{wg}+\alpha_w) + 1/(y_{w,-g}+\alpha_w)} and
#' z-score \eqn{\hat\delta_w/\sigma_w}.
#'
#' @param tidy Tidy tokens.
#' @param tweets Tweet tibble supplying the grouping column.
#' @param group Grouping column name.
#' @param alpha0 Total prior count (prior strength).
#' @param min_n Minimum corpus count for a word to be included.
#' @return Tibble with `group`, `word`, `n`, `log_odds`, `z`.
weighted_log_odds <- function(tidy, tweets, group, alpha0 = 1000, min_n = 10) {
  counts <- relative_frequencies(tidy, tweets, group) |>
    dplyr::select("group", "word", "n")
  tot <- counts |> dplyr::group_by(.data$word) |>
    dplyr::summarise(n_word = sum(.data$n), .groups = "drop") |>
    dplyr::filter(.data$n_word >= min_n) |>
    dplyr::mutate(alpha = alpha0 * .data$n_word / sum(.data$n_word))
  counts <- counts |>
    tidyr::complete(group, word = tot$word, fill = list(n = 0)) |>
    dplyr::inner_join(tot, by = "word") |>
    dplyr::group_by(.data$group) |>
    dplyr::mutate(n_group = sum(.data$n)) |>
    dplyr::ungroup() |>
    dplyr::mutate(n_total = sum(tot$n_word),
                  y_rest = .data$n_word - .data$n,
                  n_rest = .data$n_total - .data$n_group,
                  log_odds = log((.data$n + .data$alpha) / (.data$n_group + alpha0 - .data$n - .data$alpha)) -
                    log((.data$y_rest + .data$alpha) / (.data$n_rest + alpha0 - .data$y_rest - .data$alpha)),
                  var = 1 / (.data$n + .data$alpha) + 1 / (.data$y_rest + .data$alpha),
                  z = .data$log_odds / sqrt(.data$var))
  dplyr::select(counts, "group", "word", "n", "log_odds", "z")
}

#' Plot the most distinctive words per group
#'
#' @param lo Output of [weighted_log_odds()].
#' @param k Number of words per group.
#' @return A ggplot.
plot_log_odds <- function(lo, k = 12) {
  top <- lo |>
    dplyr::group_by(.data$group) |>
    dplyr::slice_max(.data$z, n = k, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::mutate(word = tidytext::reorder_within(.data$word, .data$z, .data$group))
  ggplot2::ggplot(top, ggplot2::aes(.data$z, .data$word, fill = .data$group)) +
    ggplot2::geom_col(show.legend = FALSE) +
    tidytext::scale_y_reordered() +
    ggplot2::facet_wrap(~ group, scales = "free") +
    ggplot2::labs(x = "z-score of weighted log-odds", y = NULL) +
    theme_bankx()
}

#' Count n-grams in cleaned text, keeping negations
#'
#' Bigrams are extracted from the *cleaned but unfiltered* text and only then
#' filtered, so that a bigram is dropped only if either word is an (amended)
#' stop word. This preserves phrases such as "not working".
#'
#' @param tweets Tweet tibble with `tweet_id`, `text`.
#' @param n Order of the n-gram.
#' @return Tibble with `tweet_id` and `ngram`.
extract_ngrams <- function(tweets, n = 2L) {
  sw <- amended_stop_words()
  ng <- tweets |>
    dplyr::transmute(.data$tweet_id, text = clean_text(.data$text)) |>
    dplyr::mutate(text = stringr::str_replace_all(.data$text, "[@#]\\w+", " ")) |>
    tidytext::unnest_tokens("ngram", "text", token = "ngrams", n = n) |>
    dplyr::filter(!is.na(.data$ngram))
  parts <- stringr::str_split_fixed(ng$ngram, " ", n)
  parts[] <- expand_abbreviations(group_numbers(parts))
  keep <- rowSums(matrix(parts %in% sw, ncol = n)) == 0
  ng$ngram <- apply(parts, 1, paste, collapse = " ")
  ng[keep, ]
}

#' Zipf rank-frequency plot
#'
#' @param zt Output of [zipf_table()].
#' @param zf Output of [fit_zipf()].
#' @return A ggplot on log-log axes with the fitted line.
plot_zipf <- function(zt, zf) {
  b <- stats::coef(zf$fit)
  ggplot2::ggplot(zt, ggplot2::aes(.data$rank, .data$freq)) +
    ggplot2::geom_point(alpha = 0.4, size = 0.8) +
    ggplot2::geom_abline(intercept = b[1] / log(10), slope = b[2], colour = "#C0392B") +
    ggplot2::scale_x_log10() + ggplot2::scale_y_log10() +
    ggplot2::labs(x = "Rank r (log scale)", y = "Relative frequency f(r) (log scale)") +
    theme_bankx()
}
