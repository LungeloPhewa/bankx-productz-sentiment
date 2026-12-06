#' Text preprocessing: cleaning, tokenisation and filtering
#'
#' Functions that map raw tweets to tidy text (one token per row). The design
#' follows the lecture notes (regular expressions, `unnest_tokens()`, stop
#' words) and the preprocessing sequence of Kazmaier and van Vuuren (2020):
#' tokenise, filter stop words with an *amended* list that keeps negations and
#' intensifiers, group numbers into a single `num` token, normalise case and
#' expand common abbreviations.
#'
#' @keywords internal
NULL

#' Regular expression used to split tweets into tokens
#'
#' Splits on any character that is *not* a word character, underscore, `#`,
#' `@` or apostrophe, so hashtags, mentions and contractions survive as single
#' tokens.
TOKEN_REGEX <- "[^\\w_#@']"

#' Regular expression matching URLs and HTML entities to be removed
URL_REGEX <- "(https?://\\S+)|(www\\.\\S+)|&amp;|&lt;|&gt;"

#' Words removed from the stop-word list because they carry sentiment
#'
#' Negations reverse polarity and intensifiers change magnitude, so removing
#' them would destroy information (Kazmaier and van Vuuren, 2020, Sec. 4.1).
KEEP_WORDS <- c("no", "not", "nor", "never", "nothing", "nobody", "without",
                "but", "don't", "doesn't", "didn't", "isn't", "wasn't", "aren't",
                "weren't", "won't", "wouldn't", "can't", "cannot", "couldn't",
                "very", "too", "really", "still", "again")

#' Negation words used for polarity reversal
NEGATORS <- c("no", "not", "never", "nothing", "nobody", "without", "don't",
              "doesn't", "didn't", "isn't", "wasn't", "aren't", "won't",
              "can't", "cannot", "couldn't", "nor")

#' Abbreviation dictionary used for normalisation (inverse of the noise channel)
EXPANSIONS <- c(pls = "please", u = "you", gr8 = "great", thx = "thanks",
                coz = "because", mins = "minutes", rly = "really", ppl = "people",
                ur = "your", tmrw = "tomorrow", `2day` = "today", b4 = "before",
                smh = "smh")

#' Emoji to token dictionary
#'
#' Emojis are informative about sentiment; mapping them to word-like tokens
#' lets every downstream method use them.
EMOJI_TOKENS <- c("\U0001F621" = " emo_angry ", "\U0001F624" = " emo_angry ",
                  "\U0001F914" = " emo_thinking ", "\U0001F60D" = " emo_love ",
                  "\U0001F44F" = " emo_clap ", "\U0001F643" = " emo_upsidedown ")

#' Amended stop-word list
#'
#' The tidytext `stop_words` lexicon (SMART, snowball and onix lists) minus
#' (i) [KEEP_WORDS] and (ii) every word that carries polarity in the Bing
#' lexicon, plus a few service words. The SMART list contains, for example,
#' "good", "great", "best", "like", "sorry", "thank", "useful" and "working";
#' removing them would delete sentiment before any model sees it.
#'
#' @return Character vector of stop words.
amended_stop_words <- function() {
  sw <- unique(tidytext::stop_words$word)
  polar <- unique(tidytext::get_sentiments("bing")$word)
  setdiff(sw, c(KEEP_WORDS, polar, "working", "help", "helpful", "ok", "okay",
                "thanks", "appreciate", "welcome", "sure"))
}

#' Stop words that would delete sentiment if not amended
#'
#' @return Character vector: words in the tidytext stop list that carry
#'   polarity in the Bing lexicon.
polar_stop_words <- function() {
  intersect(unique(tidytext::stop_words$word), unique(tidytext::get_sentiments("bing")$word))
}

#' Clean raw tweet text
#'
#' Applies, in order: emoji mapping, URL/HTML-entity removal, curly to
#' straight apostrophes, lower-casing, and whitespace squishing.
#'
#' @param x Character vector of raw tweets.
#' @param lower Whether to convert to lower case.
#' @return Character vector of cleaned tweets.
#' @examples
#' clean_text("Hey @BankX the APP crashed https://t.co/abc \U0001F621")
clean_text <- function(x, lower = TRUE) {
  for (e in names(EMOJI_TOKENS)) x <- stringr::str_replace_all(x, stringr::fixed(e), EMOJI_TOKENS[[e]])
  x <- stringr::str_replace_all(x, URL_REGEX, " ")
  x <- stringr::str_replace_all(x, "’", "'")
  if (lower) x <- stringr::str_to_lower(x)
  stringr::str_squish(x)
}

#' Replace numeric tokens by a single `num` token
#'
#' A token is treated as a number if it contains more digits than
#' non-digits (so `r250` and `503` become `num`, but `gr8` and `2day` do not),
#' following Kazmaier and van Vuuren (2020).
#'
#' @param tokens Character vector of tokens.
#' @return Character vector with numbers grouped.
group_numbers <- function(tokens) {
  n_digit <- stringr::str_count(tokens, "[0-9]")
  is_num <- n_digit > (nchar(tokens) - n_digit)
  tokens[is_num] <- "num"
  tokens
}

#' Expand abbreviations to their full form
#'
#' @param tokens Character vector of tokens.
#' @return Character vector with abbreviations expanded.
expand_abbreviations <- function(tokens) {
  hit <- tokens %in% names(EXPANSIONS)
  tokens[hit] <- unname(EXPANSIONS[tokens[hit]])
  tokens
}

#' Tokenise tweets into tidy text
#'
#' @param tweets Data frame with columns `tweet_id` and `text`.
#' @param remove_stop Whether to remove (amended) stop words.
#' @param normalise Whether to group numbers and expand abbreviations.
#' @return Tidy tibble with columns `tweet_id`, `position` and `word`.
tokenise_tweets <- function(tweets, remove_stop = TRUE, normalise = TRUE) {
  tidy <- tweets |>
    dplyr::select("tweet_id", "text") |>
    dplyr::mutate(text = clean_text(.data$text)) |>
    tidytext::unnest_tokens("word", "text", token = "regex",
                            pattern = TOKEN_REGEX, to_lower = FALSE) |>
    dplyr::filter(.data$word != "") |>
    dplyr::group_by(.data$tweet_id) |>
    dplyr::mutate(position = dplyr::row_number()) |>
    dplyr::ungroup()
  if (normalise) {
    tidy <- dplyr::mutate(tidy, word = expand_abbreviations(group_numbers(.data$word)))
  }
  if (remove_stop) {
    tidy <- dplyr::filter(tidy, !.data$word %in% amended_stop_words())
  }
  tidy |> dplyr::select("tweet_id", "position", "word")
}

#' Vocabulary size after each preprocessing step
#'
#' Recreates the logic of Table 1 in Kazmaier and van Vuuren (2020): the
#' number of distinct types after cumulatively adding each step.
#'
#' @param tweets Data frame with `tweet_id` and `text`.
#' @return Tibble with columns `step`, `description`, `types`.
vocabulary_reduction <- function(tweets) {
  raw <- tweets$text
  split_tokens <- function(x) unlist(strsplit(x, TOKEN_REGEX, perl = TRUE))
  tok_raw <- split_tokens(raw)
  tok_raw <- tok_raw[tok_raw != ""]

  no_url <- stringr::str_replace_all(raw, URL_REGEX, " ")
  t1 <- split_tokens(no_url); t1 <- t1[t1 != ""]
  sw_full <- unique(tidytext::stop_words$word)
  t2 <- t1[!tolower(t1) %in% sw_full]
  t3 <- t1[!tolower(t1) %in% amended_stop_words()]
  t4 <- group_numbers(t3)
  t5 <- tolower(t4)
  t6 <- expand_abbreviations(t5)
  t6 <- t6[!t6 %in% amended_stop_words()]

  tibble::tibble(
    step = 1:7,
    description = c("Tokenisation only",
                    "+ URL and HTML entity removal",
                    "+ stop-word removal (full list)",
                    "+ stop-word removal (amended list, replaces step 3)",
                    "+ grouping of numbers into 'num'",
                    "+ case normalisation",
                    "+ abbreviation expansion"),
    types = c(length(unique(tok_raw)), length(unique(t1)), length(unique(t2)),
              length(unique(t3)), length(unique(t4)), length(unique(t5)),
              length(unique(t6)))
  )
}

#' Rank-frequency table for Zipf's law
#'
#' @param tidy Tidy tokens (column `word`).
#' @return Tibble with `word`, `n`, `rank`, `freq` (relative frequency).
zipf_table <- function(tidy) {
  tidy |>
    dplyr::count(.data$word, sort = TRUE) |>
    dplyr::mutate(rank = dplyr::row_number(), freq = .data$n / sum(.data$n))
}

#' Estimate the Zipf exponent by least squares on the log-log scale
#'
#' Fits `log f_r = log C - s log r` over a middle range of ranks, avoiding the
#' head (very common words) and the tail (hapax legomena).
#'
#' @param zt Output of [zipf_table()].
#' @param ranks Integer vector of length 2 giving the rank range used.
#' @return A list with the fitted `lm` object and the exponent estimate `s`.
fit_zipf <- function(zt, ranks = c(5L, 300L)) {
  sub <- dplyr::filter(zt, .data$rank >= ranks[1], .data$rank <= ranks[2])
  fit <- stats::lm(log(freq) ~ log(rank), data = sub)
  list(fit = fit, s = -unname(stats::coef(fit)[2]))
}
