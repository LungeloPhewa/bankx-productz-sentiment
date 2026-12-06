#' Simulate the "BankX tweets about Product Z" corpus
#'
#' This script implements the data generating process (DGP) described in the
#' chapter *Simulating the corpus*. Every tweet is produced by a hierarchical
#' generative model:
#'
#' 1. a posting date `t` drawn from a non-homogeneous intensity `lambda(t)`;
#' 2. customer covariates (segment, channel, province, followers);
#' 3. an aspect `a` drawn from a time-varying multinomial-logit model;
#' 4. a true sentiment `y` drawn from a multinomial-logit model in
#'    `(a, segment, channel, t)`;
#' 5. a surface text drawn from aspect-by-sentiment phrase banks, corrupted by
#'    a noise channel (abbreviations, typos, casing, elongation);
#' 6. engagement counts from negative binomial models;
#' 7. noisy human annotations for a random labelled subset.
#'
#' All randomness is controlled by an explicit seed.
#'
#' @keywords internal
NULL

# ---------------------------------------------------------------------------
# Phrase banks
# ---------------------------------------------------------------------------

#' Aspect-by-sentiment phrase banks
#'
#' A nested list `PHRASES[[aspect]][[sentiment]]` of template sentences.
#' Templates may contain the slots `{amt}`, `{mins}`, `{days}` and `{n}`,
#' filled by [fill_slots()]. Negative templates deliberately include negated
#' positive words ("not happy") and positive templates include negated
#' negative words ("no more queues") so that negation handling matters.
PHRASES <- list(
  app = list(
    negative = c(
      "the app keeps crashing every time i open product z",
      "cannot log in to the app since the update",
      "the new app update is a disaster, nothing loads",
      "app froze halfway through a payment, not happy",
      "biometric login stopped working after the update",
      "otp never arrives so i am locked out of the app",
      "the app is so slow it is useless",
      "why does the app log me out every two minutes",
      "app says error 503 again, this is ridiculous",
      "the latest update broke the balance screen",
      "been trying to open the app for {mins} minutes, still nothing",
      "the android app is unusable after the update"
    ),
    neutral = c(
      "is there a way to change my login pin on the app",
      "which app version supports product z",
      "does the app work on older phones",
      "where do i find product z in the app menu",
      "how do i enable biometric login on the app",
      "is the app update compulsory",
      "can i use product z on the web or only the app",
      "the app asked me to update today"
    ),
    positive = c(
      "the new app is so smooth, love the redesign",
      "setting up product z on the app took two minutes",
      "app works perfectly now, thanks for the quick fix",
      "biometric login is fast and easy",
      "honestly the best banking app i have used",
      "no more crashes since the hot fix, great job",
      "love how easy the app makes budgeting",
      "the app notifications are actually helpful"
    )
  ),
  fees = list(
    negative = c(
      "R{amt} monthly fee for product z is daylight robbery",
      "why was i charged R{amt} without any warning",
      "the new fees are ridiculous, thinking of closing my account",
      "hidden charges everywhere, not impressed",
      "another fee increase, this is unacceptable",
      "paying R{amt} a month for this is a joke",
      "you increased the fee but the service got worse",
      "too expensive compared to other banks"
    ),
    neutral = c(
      "what is the monthly fee for product z",
      "are there any transaction fees on product z",
      "is the fee the same for students",
      "where can i see the full fee structure",
      "does product z have a monthly fee or pay as you transact",
      "will the fee change next year"
    ),
    positive = c(
      "no monthly fee for students, brilliant",
      "fees are fair compared to my old bank",
      "love that product z has no hidden charges",
      "finally a bank account that does not rip me off",
      "the fee waiver saved me R{amt} this month",
      "cheapest banking i have had, very happy"
    )
  ),
  service = list(
    negative = c(
      "on hold for {mins} minutes, still no help",
      "the call centre keeps transferring me, terrible service",
      "nobody at the branch could help with product z",
      "waited {mins} minutes in the queue and was sent home",
      "the agent was rude and unhelpful",
      "logged a complaint {days} days ago and nobody responded",
      "your consultants do not understand your own product",
      "customer service is not helpful at all"
    ),
    neutral = c(
      "what are the call centre hours for product z queries",
      "can i open product z at a branch",
      "is there a whatsapp number for support",
      "who do i contact about product z",
      "do i need an appointment at the branch",
      "where is the nearest branch that does product z"
    ),
    positive = c(
      "the consultant sorted out my problem in five minutes",
      "great service at the branch today, thank you",
      "the agent was patient and very helpful",
      "no long queues, in and out in ten minutes",
      "support replied within minutes, impressive",
      "shout out to the call centre team, amazing help"
    )
  ),
  payments = list(
    negative = c(
      "my product z card was declined at the till again",
      "tap to pay does not work half the time",
      "instant payment took {days} days to clear",
      "card declined but the money was still deducted",
      "transfer failed and my money is missing",
      "could not pay for groceries, so embarrassing",
      "payments keep failing, this is a nightmare",
      "debit order bounced even though i had money"
    ),
    neutral = c(
      "how long do instant payments take with product z",
      "can i use the product z card overseas",
      "is there a daily limit on transfers",
      "does tap to pay work with my phone",
      "how do i add my card to my phone wallet",
      "can i schedule payments on product z"
    ),
    positive = c(
      "tap to pay with product z is super quick",
      "instant payments actually are instant, love it",
      "card works everywhere, never had an issue",
      "paying with my phone is so convenient",
      "transfers are fast and free, excellent",
      "virtual card made online shopping safe and easy"
    )
  ),
  rewards = list(
    negative = c(
      "still waiting for my cashback from {days} days ago",
      "the rewards points never reflect",
      "cashback promised but not paid, misleading",
      "rewards programme is a scam, nothing works",
      "voucher codes do not work at any store",
      "you changed the rewards terms without telling us"
    ),
    neutral = c(
      "how does the cashback on product z work",
      "where can i see my reward points",
      "which stores are part of the rewards programme",
      "when is cashback paid out",
      "does the cashback boost apply to old customers"
    ),
    positive = c(
      "got R{amt} cashback this month, love product z",
      "the cashback boost is amazing",
      "rewards are actually worth it, well done",
      "earned enough points for a free coffee, happy",
      "best rewards of any bank, highly recommend",
      "cashback paid on time, excellent"
    )
  ),
  security = list(
    negative = c(
      "fraudsters took R{amt} from my product z account",
      "my account was blocked and nobody can tell me why",
      "sim swap fraud and the bank did nothing",
      "got a scam call pretending to be bankx, worried",
      "suspicious transaction flagged too late, angry",
      "the security checks are so annoying i gave up"
    ),
    neutral = c(
      "how do i report a suspicious transaction",
      "is this sms from bankx legit",
      "how do i freeze my product z card",
      "what security features does product z have",
      "how do i reset my security questions"
    ),
    positive = c(
      "fraud team stopped a scam on my account, thank you",
      "love the instant card freeze feature",
      "feel safe banking with product z",
      "the security alerts are quick and reassuring",
      "blocked a fake transaction in seconds, impressed"
    )
  )
)

#' Sarcastic negative templates
#'
#' Negative tweets written with positive words. These are a known failure
#' mode for lexicon-based methods and test whether supervised models learn
#' context.
SARCASM <- c(
  "love waiting {mins} minutes on hold, great job",
  "wow another crash, brilliant update",
  "amazing how my card gets declined every single day",
  "thanks for the R{amt} fee, really appreciate it",
  "great, locked out of the app again",
  "so happy to pay more for less"
)

#' Generic, low-information templates by sentiment
#'
#' Short tweets whose polarity is carried by idiom rather than by
#' aspect-specific words ("here we go again"). An optional aspect keyword is
#' appended. They are hard for every method and for annotators.
GENERIC <- list(
  negative = c("here we go again", "every single time", "typical bankx",
               "why is it always like this", "unbelievable", "i give up",
               "same story different day", "seriously?", "what now"),
  neutral = c("ok", "noted", "interesting", "hmm", "fair enough", "we will see",
              "just wondering", "following this"),
  positive = c("finally", "about time", "can't complain", "not bad at all",
               "this is the way", "nice one", "keep it up", "so far so good")
)

#' Aspect context phrases
#'
#' Short adverbial phrases that situate a tweet within its aspect ("on my
#' monthly statement", "at the till"). Customers writing about the same aspect
#' repeatedly use the same nouns; these phrases give each aspect a shared
#' vocabulary across sentiment classes, which is what a topic model needs.
CONTEXT <- list(
  app = c("on the product z app", "since the latest app update", "on my android phone",
          "on the app login screen", "in the app on my iphone", "after the app update"),
  fees = c("on my monthly statement", "with the new monthly fee", "looking at my bank charges",
           "on the fee schedule", "after the fee increase", "with these account fees"),
  service = c("at the branch", "with the call centre", "from your support team",
              "with the consultant", "at the branch queue", "on the support line"),
  payments = c("at the till", "with my product z card", "for an instant payment",
               "with tap to pay", "for my eft transfer", "at the card machine"),
  rewards = c("for the cashback", "with my reward points", "on the rewards page",
              "with the cashback boost", "for my rewards vouchers", "on my points balance"),
  security = c("after the fraud alert", "about a suspicious transaction",
               "with my security pin", "after a scam sms", "with the fraud team",
               "about my blocked card")
)

#' Aspect keywords appended to generic tweets
ASPECT_KEYWORDS <- c(app = "the app", fees = "the fees", service = "the call centre",
                     payments = "my card", rewards = "the cashback",
                     security = "the fraud team")

#' Neutral questions that contain polar words
#'
#' Information requests that mention words a lexicon scores as positive or
#' negative ("declined", "safe", "worth"). Their true sentiment is neutral.
POLAR_QUESTIONS <- c(
  "how do i fix a declined card", "is the cashback boost worth it",
  "what happens if my card gets blocked", "is it safe to use product z overseas",
  "how do i report fraud on product z", "does the free tier have hidden fees",
  "is the app crash after the update a known problem",
  "what is the best way to contact support", "how do i dispute a wrong charge",
  "is there a penalty for closing the account early"
)

OPENERS <- c("", "", "", "", "hey @bankx", "@bankx", "@bankx_help",
             "dear bankx,", "honestly", "so", "ok so", "update:")

CLOSERS <- list(
  negative = c("", "", "", "fix this", "please sort this out",
               "\U0001F621", "\U0001F624", "smh", "#fail", "!!!", "#bankxfail"),
  neutral  = c("", "", "", "thanks", "anyone?", "\U0001F914", "please advise", "?"),
  positive = c("", "", "", "thanks bankx", "\U0001F60D", "\U0001F44F",
               "#happycustomer", "well done", "!!")
)

HASHTAGS <- c("#productz", "#bankx", "#banking", "#fintech", "#mzansi")

#' Synonym sets used for lexical variation
#'
#' Each name is a word that may appear in a template; the value is a set of
#' interchangeable alternatives (including the word itself). Substitution
#' enlarges the effective vocabulary so that classifiers cannot simply
#' memorise templates.
SYNONYMS <- list(
  terrible = c("terrible", "awful", "horrible", "pathetic", "shocking"),
  ridiculous = c("ridiculous", "absurd", "insane", "a joke"),
  great = c("great", "excellent", "fantastic", "awesome", "superb"),
  love = c("love", "really like", "adore", "enjoy"),
  amazing = c("amazing", "incredible", "outstanding", "brilliant"),
  helpful = c("helpful", "supportive", "useful"),
  easy = c("easy", "simple", "effortless"),
  quick = c("quick", "fast", "speedy"),
  slow = c("slow", "sluggish", "laggy"),
  happy = c("happy", "pleased", "satisfied", "chuffed"),
  angry = c("angry", "furious", "livid", "upset"),
  app = c("app", "app", "app", "application"),
  money = c("money", "money", "cash", "funds"),
  disaster = c("disaster", "mess", "shambles", "nightmare"),
  worried = c("worried", "concerned", "nervous"),
  impressed = c("impressed", "blown away", "amazed")
)

#' Contrastive clauses joined with "but"
#'
#' Mixed-opinion tweets: a core opinion followed by an opposite-polarity
#' clause about another aspect. The true sentiment remains that of the core
#' clause (the customer's main point), which makes these tweets genuinely
#' ambiguous for both lexicons and annotators.
CONTRAST <- list(
  positive = c("but the app is still slow", "but the fees are too high",
               "but the call centre is useless", "but cashback takes forever"),
  negative = c("but the cashback is nice", "but the staff were friendly",
               "but tap to pay is quick", "but the app looks good")
)

#' Common abbreviations used by the noise channel
ABBREVIATIONS <- c(
  "please" = "pls", "you" = "u", "great" = "gr8", "thanks" = "thx",
  "because" = "coz", "minutes" = "mins", "really" = "rly", "people" = "ppl",
  "your" = "ur", "tomorrow" = "tmrw", "today" = "2day", "before" = "b4"
)

# ---------------------------------------------------------------------------
# Generative model components
# ---------------------------------------------------------------------------

#' Softmax of a numeric vector or of each row of a matrix
#'
#' Computes `exp(eta - max(eta)) / sum(exp(eta - max(eta)))`, which is
#' numerically stable for large linear predictors.
#'
#' @param eta Numeric vector or matrix of linear predictors.
#' @return Probabilities of the same shape, each vector/row summing to one.
#' @examples
#' softmax(c(0, 1, 2))
softmax <- function(eta) {
  if (is.matrix(eta)) {
    m <- apply(eta, 1, max)
    e <- exp(eta - m)
    return(e / rowSums(e))
  }
  e <- exp(eta - max(eta))
  e / sum(e)
}

#' Daily tweet intensity lambda(t)
#'
#' Baseline volume with a launch spike that decays exponentially, a weekly
#' cycle, and bursts during the app-update and fee-increase events.
#'
#' @param dates Vector of `Date`s.
#' @return Numeric vector of expected daily counts (unnormalised).
tweet_intensity <- function(dates) {
  d_launch <- as.numeric(dates - as.Date("2025-02-01"))
  wday <- as.integer(format(dates, "%u"))
  base <- 14 + 40 * exp(-d_launch / 10)
  weekly <- ifelse(wday %in% c(6, 7), 0.8, 1.05)
  bug <- 1 + 1.6 * (dates >= as.Date("2025-06-15") & dates < as.Date("2025-07-20")) *
    exp(-as.numeric(dates - as.Date("2025-06-15")) / 20)
  fee <- 1 + 1.0 * (dates >= as.Date("2025-09-01")) *
    exp(-as.numeric(dates - as.Date("2025-09-01")) / 14)
  boost <- 1 + 0.6 * (dates >= as.Date("2025-10-15")) *
    exp(-as.numeric(dates - as.Date("2025-10-15")) / 10)
  base * weekly * bug * fee * boost
}

#' Aspect probabilities pi(t) for a vector of dates
#'
#' Multinomial logit with baseline log-odds `theta` and additive event
#' shifts: the app aspect becomes more prevalent during the v2.0 bug window,
#' fees after the fee increase, and rewards after the cashback boost.
#'
#' @param dates Vector of `Date`s.
#' @return Matrix with one row per date and one column per aspect.
aspect_probabilities <- function(dates) {
  theta <- c(app = 0.4, fees = 0.0, service = 0.1, payments = 0.2,
             rewards = -0.2, security = -0.5)
  eta <- matrix(theta, nrow = length(dates), ncol = length(theta),
                byrow = TRUE, dimnames = list(NULL, names(theta)))
  in_bug <- dates >= as.Date("2025-06-15") & dates < as.Date("2025-07-20")
  eta[, "app"] <- eta[, "app"] + 1.2 * in_bug
  eta[, "fees"] <- eta[, "fees"] + 1.0 * (dates >= as.Date("2025-09-01")) *
    exp(-as.numeric(dates - as.Date("2025-09-01")) / 45)
  eta[, "rewards"] <- eta[, "rewards"] + 1.1 * (dates >= as.Date("2025-10-15")) *
    exp(-as.numeric(dates - as.Date("2025-10-15")) / 30)
  softmax(eta)
}

#' Sentiment linear predictors for each tweet
#'
#' Multinomial logit with `neutral` as the reference class
#' (`eta_neutral = 0`). Effects are on the log-odds scale relative to
#' neutral.
#'
#' @param aspect Character vector of aspects.
#' @param segment Character vector of customer segments.
#' @param channel Character vector of channels.
#' @param date Vector of `Date`s.
#' @return An n x 3 matrix of linear predictors (negative, neutral, positive).
sentiment_predictors <- function(aspect, segment, channel, date) {
  # aspect main effects: (negative, positive) log-odds vs neutral
  a_neg <- c(app = 0.6, fees = 1.0, service = 0.9, payments = 0.7,
             rewards = -0.2, security = 0.5)
  a_pos <- c(app = 0.4, fees = -0.6, service = 0.0, payments = 0.5,
             rewards = 0.9, security = 0.1)
  s_neg <- c(student = -0.2, retail = 0, premium = 0.3, business = 0.4)
  s_pos <- c(student = 0.3, retail = 0, premium = -0.1, business = -0.3)

  in_bug <- date >= as.Date("2025-06-15") & date < as.Date("2025-07-20")
  after_fix <- date >= as.Date("2025-07-20")
  after_fee <- date >= as.Date("2025-09-01")
  after_boost <- date >= as.Date("2025-10-15")

  eta_neg <- a_neg[aspect] + s_neg[segment] +
    1.6 * (aspect == "app") * in_bug * (channel == "android") +
    0.6 * (aspect == "app") * in_bug * (channel != "android") -
    0.4 * (aspect == "app") * after_fix +
    0.9 * (aspect == "fees") * after_fee
  eta_pos <- a_pos[aspect] + s_pos[segment] +
    0.5 * (aspect == "app") * after_fix -
    0.5 * (aspect == "fees") * after_fee +
    0.8 * (aspect == "rewards") * after_boost
  cbind(negative = unname(eta_neg), neutral = 0, positive = unname(eta_pos))
}

#' Draw one category per row of a probability matrix
#'
#' Uses the inverse-CDF method: for each row, draw `u ~ U(0, 1)` and return
#' the first column whose cumulative probability exceeds `u`.
#'
#' @param p Matrix of probabilities (rows sum to one) with column names.
#' @return Character vector of sampled column names.
rcategorical <- function(p) {
  u <- stats::runif(nrow(p))
  cp <- t(apply(p, 1, cumsum))
  idx <- rowSums(cp < u) + 1L
  colnames(p)[pmin(idx, ncol(p))]
}

#' Fill template slots with random values
#'
#' @param x Character vector of templates.
#' @return Character vector with `{amt}`, `{mins}`, `{days}` replaced.
fill_slots <- function(x) {
  n <- length(x)
  x <- stringr::str_replace_all(x, "\\{amt\\}", as.character(sample(c(15, 25, 49, 65, 99, 120, 250, 500, 1200), n, TRUE)))
  x <- stringr::str_replace_all(x, "\\{mins\\}", as.character(sample(c(20, 35, 45, 60, 90), n, TRUE)))
  x <- stringr::str_replace_all(x, "\\{days\\}", as.character(sample(2:21, n, TRUE)))
  x
}

#' Replace words by randomly chosen synonyms
#'
#' For every word in [SYNONYMS] present in a tweet, the word is replaced by a
#' draw from its synonym set (which includes the word itself), independently
#' per tweet.
#'
#' @param x Character vector.
#' @return Character vector with substitutions.
substitute_synonyms <- function(x) {
  for (w in names(SYNONYMS)) {
    pat <- paste0("\\b", w, "\\b")
    hit <- which(stringr::str_detect(x, pat))
    if (length(hit) == 0) next
    repl <- sample(SYNONYMS[[w]], length(hit), TRUE)
    x[hit] <- vapply(seq_along(hit), function(j)
      stringr::str_replace(x[hit[j]], pat, repl[j]), character(1))
  }
  x
}

#' Apply a stochastic noise channel to clean text
#'
#' Each operation is applied independently with a small probability:
#' abbreviation substitution, character-level typos (adjacent swaps),
#' vowel elongation ("sooo"), and upper-casing for emphasis. This mimics the
#' noisy register of social media described by Kazmaier and van Vuuren (2020).
#'
#' @param x Character vector of tweets.
#' @param p_abbrev Probability that each known word is abbreviated.
#' @param p_typo Probability that a tweet receives one typo.
#' @param p_upper Probability that a tweet is shouted in upper case.
#' @return Character vector of noisy tweets.
add_noise <- function(x, p_abbrev = 0.35, p_typo = 0.12, p_upper = 0.06) {
  for (w in names(ABBREVIATIONS)) {
    hit <- stringr::str_detect(x, paste0("\\b", w, "\\b")) & stats::runif(length(x)) < p_abbrev
    x[hit] <- stringr::str_replace_all(x[hit], paste0("\\b", w, "\\b"), ABBREVIATIONS[[w]])
  }
  typo <- which(stats::runif(length(x)) < p_typo)
  for (i in typo) {
    words <- strsplit(x[i], " ", fixed = TRUE)[[1]]
    long <- which(nchar(words) >= 5 & !grepl("[@#0-9]", words))
    if (length(long) == 0) next
    j <- long[sample.int(length(long), 1)]
    ch <- strsplit(words[j], "")[[1]]
    k <- sample.int(length(ch) - 1, 1)
    ch[c(k, k + 1)] <- ch[c(k + 1, k)]
    words[j] <- paste(ch, collapse = "")
    x[i] <- paste(words, collapse = " ")
  }
  elong <- stats::runif(length(x)) < 0.05
  x[elong] <- stringr::str_replace(x[elong], "\\bso\\b", "sooo")
  up <- stats::runif(length(x)) < p_upper
  x[up] <- toupper(x[up])
  x
}

#' Compose tweet texts from aspects and sentiments
#'
#' @param aspect Character vector of aspects.
#' @param sentiment Character vector of true sentiments.
#' @param p_sarcasm Probability that a negative tweet is sarcastic.
#' @param p_mixed Probability of appending a clause from a second aspect.
#' @param p_contrast Probability that an opinionated tweet gets a "but" clause
#'   of opposite polarity.
#' @param p_generic Probability that a tweet is generic (low information).
#' @param p_polar_question Probability that a neutral tweet is a question
#'   containing polar words.
#' @param p_context Probability of appending an aspect context phrase.
#' @return A list with elements `text` (character), `sarcastic` (logical)
#'   and `difficulty` (factor: clear, contrast, polar_question, generic,
#'   sarcastic).
compose_text <- function(aspect, sentiment, p_sarcasm = 0.12, p_mixed = 0.10,
                         p_contrast = 0.15, p_generic = 0.10,
                         p_polar_question = 0.35, p_context = 0.65) {
  n <- length(aspect)
  core <- vapply(seq_len(n), function(i) {
    bank <- PHRASES[[aspect[i]]][[sentiment[i]]]
    bank[sample.int(length(bank), 1)]
  }, character(1))
  sarcastic <- sentiment == "negative" & stats::runif(n) < p_sarcasm
  core[sarcastic] <- SARCASM[sample.int(length(SARCASM), sum(sarcastic), TRUE)]

  # generic low-information tweets
  generic <- !sarcastic & stats::runif(n) < p_generic
  core[generic] <- vapply(which(generic), function(i) {
    g <- sample(GENERIC[[sentiment[i]]], 1)
    if (stats::runif(1) < 0.6) paste(g, ASPECT_KEYWORDS[[aspect[i]]]) else g
  }, character(1))

  # neutral questions containing polar words
  polarq <- sentiment == "neutral" & !generic & stats::runif(n) < p_polar_question
  core[polarq] <- sample(POLAR_QUESTIONS, sum(polarq), TRUE)

  # aspect context phrase
  ctx <- !sarcastic & stats::runif(n) < p_context
  core[ctx] <- vapply(which(ctx), function(i) {
    paste(core[i], sample(CONTEXT[[aspect[i]]], 1))
  }, character(1))

  # lexical variation by synonym substitution
  core <- substitute_synonyms(core)

  # contrastive "but" clause of opposite polarity (positive/negative cores only)
  contrast <- sentiment != "neutral" & !sarcastic & !generic & stats::runif(n) < p_contrast
  core[contrast] <- vapply(which(contrast), function(i) {
    paste(core[i], sample(CONTRAST[[sentiment[i]]], 1))
  }, character(1))

  # occasional second clause from another aspect, with neutral sentiment
  mixed <- stats::runif(n) < p_mixed
  second <- vapply(seq_len(n), function(i) {
    if (!mixed[i]) return("")
    a2 <- sample(setdiff(ASPECT_LEVELS, aspect[i]), 1)
    bank <- PHRASES[[a2]][["neutral"]]
    paste("also", bank[sample.int(length(bank), 1)])
  }, character(1))

  opener <- sample(OPENERS, n, TRUE)
  closer <- vapply(sentiment, function(s) sample(CLOSERS[[s]], 1), character(1))
  tags <- vapply(seq_len(n), function(i) {
    k <- sample(0:2, 1, prob = c(0.45, 0.4, 0.15))
    if (k == 0) "" else paste(sample(HASHTAGS, k), collapse = " ")
  }, character(1))
  url <- ifelse(stats::runif(n) < 0.08,
                paste0("https://t.co/", vapply(seq_len(n), function(i)
                  paste(sample(c(letters, 0:9), 10, TRUE), collapse = ""), character(1))),
                "")
  text <- paste(opener, fill_slots(core), second, closer, tags, url)
  text <- stringr::str_squish(text)
  list(text = add_noise(text), sarcastic = unname(sarcastic),
       difficulty = factor(ifelse(sarcastic, "sarcastic",
                           ifelse(generic, "generic",
                           ifelse(contrast, "contrast",
                           ifelse(polarq, "polar_question", "clear")))),
                           levels = c("clear", "contrast", "polar_question",
                                      "generic", "sarcastic")))
}

#' Simulate noisy human annotations
#'
#' Two annotators label each tweet. Each reports the true class with
#' probability `accuracy`; errors fall on `neutral` with probability
#' `p_err_neutral` (annotators hedge towards neutral) and otherwise on the
#' remaining class. Disagreements are resolved by a third annotator and a
#' majority vote; if all three differ, the third annotator's label is used.
#'
#' @param truth Character vector of true sentiments.
#' @param accuracy Per-annotator probability of reporting the truth; either a
#'   scalar or a vector with one value per tweet (harder tweets get lower
#'   accuracy).
#' @param p_err_neutral Probability that an error is a neutral label.
#' @return A tibble with columns `annot_1`, `annot_2`, `annot_3` and `label`.
simulate_annotations <- function(truth, accuracy = 0.9, p_err_neutral = 0.6) {
  one <- function(y) {
    correct <- stats::runif(length(y)) < rep_len(accuracy, length(y))
    out <- y
    wrong <- which(!correct)
    for (i in wrong) {
      others <- setdiff(SENTIMENT_LEVELS, y[i])
      if ("neutral" %in% others) {
        out[i] <- if (stats::runif(1) < p_err_neutral) "neutral" else setdiff(others, "neutral")
      } else {
        out[i] <- sample(others, 1)
      }
    }
    out
  }
  a1 <- one(truth)
  a2 <- one(truth)
  a3 <- ifelse(a1 == a2, NA_character_, one(truth))
  label <- ifelse(a1 == a2, a1,
                  ifelse(a3 == a1, a1, ifelse(a3 == a2, a2, a3)))
  tibble::tibble(annot_1 = a1, annot_2 = a2, annot_3 = a3, label = label)
}

#' Simulate the full BankX Product Z tweet corpus
#'
#' Implements the complete generative model. The function is deterministic
#' given `seed`.
#'
#' @param n Number of tweets.
#' @param n_labelled Number of tweets sent for human annotation.
#' @param start,end First and last posting dates.
#' @param seed Integer seed (defaults to the task seed for `"simulate"`).
#' @return A tibble with one row per tweet. Columns include `tweet_id`,
#'   `created_at`, `date`, covariates, `aspect_true`, `sentiment_true`,
#'   `sarcastic`, `difficulty`, `text`, `likes`, `retweets`, `labelled`, annotator columns
#'   and `label` (the annotated sentiment, `NA` if unlabelled).
#' @examples
#' d <- simulate_tweets(n = 200, n_labelled = 50)
simulate_tweets <- function(n = 6000, n_labelled = 2000,
                            start = as.Date("2025-02-01"),
                            end = as.Date("2025-12-31"),
                            seed = task_seed("simulate")) {
  stopifnot(n_labelled <= n)
  set_rng(seed)

  # (1) dates from a non-homogeneous intensity
  days <- seq(start, end, by = "day")
  lam <- tweet_intensity(days)
  date <- sort(sample(days, n, replace = TRUE, prob = lam / sum(lam)))
  hour <- sample(0:23, n, TRUE, prob = c(1, 1, 1, 1, 1, 2, 4, 7, 8, 7, 6, 6,
                                          7, 6, 6, 6, 7, 8, 9, 9, 8, 6, 4, 2))
  created_at <- as.POSIXct(paste(date, sprintf("%02d:%02d:%02d", hour,
                                               sample(0:59, n, TRUE), sample(0:59, n, TRUE))),
                           tz = "Africa/Johannesburg")

  # (2) customer covariates
  segment <- sample(c("student", "retail", "premium", "business"), n, TRUE,
                    prob = c(0.30, 0.45, 0.15, 0.10))
  channel <- sample(c("android", "ios", "web"), n, TRUE, prob = c(0.55, 0.35, 0.10))
  province <- sample(c("Gauteng", "Western Cape", "KwaZulu-Natal", "Eastern Cape",
                       "Free State", "Limpopo", "Mpumalanga", "North West", "Northern Cape"),
                     n, TRUE, prob = c(0.35, 0.18, 0.17, 0.08, 0.05, 0.06, 0.05, 0.04, 0.02))
  followers <- round(stats::rlnorm(n, meanlog = 5, sdlog = 1.4))

  # (3) aspects
  aspect <- rcategorical(aspect_probabilities(date))

  # (4) true sentiment
  p_sent <- softmax(sentiment_predictors(aspect, segment, channel, date))
  sentiment <- rcategorical(p_sent)

  # (5) text
  comp <- compose_text(aspect, sentiment)

  # (6) engagement
  mu_likes <- exp(0.4 + 0.7 * (sentiment == "negative") + 0.2 * (sentiment == "positive") +
                    0.25 * log1p(followers) + 0.5 * comp$sarcastic)
  likes <- stats::rnbinom(n, size = 0.9, mu = mu_likes)
  retweets <- stats::rbinom(n, size = likes, prob = ifelse(sentiment == "negative", 0.18, 0.08))

  out <- tibble::tibble(
    tweet_id = sprintf("PZ%05d", seq_len(n)),
    created_at = created_at,
    date = date,
    segment = segment,
    channel = channel,
    province = province,
    followers = followers,
    aspect_true = factor(aspect, levels = ASPECT_LEVELS),
    sentiment_true = factor(sentiment, levels = SENTIMENT_LEVELS),
    sarcastic = comp$sarcastic,
    difficulty = comp$difficulty,
    text = comp$text,
    likes = likes,
    retweets = retweets
  )

  # (7) annotation of a random subset
  lab_idx <- sort(sample.int(n, n_labelled))
  acc <- ifelse(out$difficulty[lab_idx] == "clear", 0.94, 0.75)
  ann <- simulate_annotations(as.character(out$sentiment_true[lab_idx]), accuracy = acc)
  out$labelled <- FALSE
  out$labelled[lab_idx] <- TRUE
  out$annot_1 <- NA_character_; out$annot_2 <- NA_character_
  out$annot_3 <- NA_character_; out$label <- NA_character_
  out[lab_idx, c("annot_1", "annot_2", "annot_3", "label")] <- ann
  out$label <- factor(out$label, levels = SENTIMENT_LEVELS)
  out
}

#' Write the simulated corpus and its checksum to disk
#'
#' Writes a CSV (the shareable, analysis-ready input) and an MD5 checksum
#' file so that later steps can verify that the input has not changed.
#'
#' @param tweets Tibble returned by [simulate_tweets()].
#' @param path Output CSV path.
#' @return The CSV path (invisibly), suitable for a `format = "file"` target.
write_corpus <- function(tweets, path = "data/raw/bankx_productz_tweets.csv") {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(tweets, path)
  md5 <- unname(tools::md5sum(path))
  writeLines(paste(md5, basename(path)), sub("\\.csv$", ".md5", path))
  invisible(path)
}

#' Read the corpus and validate its structure
#'
#' Fails loudly if columns are missing, if sentiment values are outside the
#' allowed set, or if the checksum does not match the recorded one.
#'
#' @param path CSV path.
#' @param check_md5 Whether to verify the MD5 checksum.
#' @return A tibble with correctly typed columns.
read_corpus <- function(path = "data/raw/bankx_productz_tweets.csv", check_md5 = TRUE) {
  if (check_md5) {
    rec <- strsplit(readLines(sub("\\.csv$", ".md5", path)), " ")[[1]][1]
    now <- unname(tools::md5sum(path))
    if (!identical(rec, now)) stop("Checksum mismatch: the input file has changed.")
  }
  d <- readr::read_csv(path, show_col_types = FALSE,
                       col_types = readr::cols(created_at = readr::col_datetime(),
                                               date = readr::col_date(),
                                               .default = readr::col_guess()))
  needed <- c("tweet_id", "date", "text", "sentiment_true", "aspect_true", "label",
              "labelled", "segment", "channel", "likes")
  miss <- setdiff(needed, names(d))
  if (length(miss)) stop("Missing columns: ", paste(miss, collapse = ", "))
  d$sentiment_true <- factor(d$sentiment_true, levels = SENTIMENT_LEVELS)
  d$label <- factor(d$label, levels = SENTIMENT_LEVELS)
  d$aspect_true <- factor(d$aspect_true, levels = ASPECT_LEVELS)
  stopifnot(!anyNA(d$sentiment_true), !anyDuplicated(d$tweet_id))
  d
}
