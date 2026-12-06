test_that("clean_text removes URLs, maps emojis and lower-cases", {
  x <- clean_text("Hey @BankX the APP crashed https://t.co/abc123 \U0001F621")
  expect_false(grepl("https", x))
  expect_true(grepl("emo_angry", x))
  expect_identical(x, tolower(x))
})

test_that("group_numbers follows the more-digits-than-letters rule", {
  expect_identical(group_numbers(c("r250", "503", "gr8", "2day", "fee")),
                   c("num", "num", "gr8", "2day", "fee"))
})

test_that("tokenisation keeps hashtags, mentions and negations", {
  d <- tibble::tibble(tweet_id = "a", text = "@bankx the app is NOT working #fail")
  w <- tokenise_tweets(d)$word
  expect_true(all(c("@bankx", "not", "#fail", "app", "working") %in% w))
  expect_false("the" %in% w)
})

test_that("negation_flags marks tokens within the window after a negator", {
  expect_identical(negation_flags(c(TRUE, FALSE, FALSE, FALSE), 2L),
                   c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(negation_flags(logical(0), 2L), logical(0))
})

test_that("negation reverses lexicon polarity", {
  d <- tibble::tibble(tweet_id = c("a", "b"), text = c("i am happy", "i am not happy"))
  s <- lexicon_scores(d, build_lexicon(FALSE), negation = TRUE)
  expect_gt(s$score[s$tweet_id == "a"], 0)
  expect_lt(s$score[s$tweet_id == "b"], 0)
})
