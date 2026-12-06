#' From sentiment to product decisions
#'
#' Statistical models that turn tweet-level sentiment and topics into
#' evidence for Product Z innovation: an interrupted time series around the
#' app release, a multinomial logit of sentiment drivers, a negative binomial
#' model of engagement, and a volume-negativity priority matrix.
#'
#' @keywords internal
NULL

#' Keywords used to name discovered topics
#'
#' An analyst names topics by reading their most relevant terms. This
#' dictionary codifies that step: a topic is named after the aspect whose
#' keywords overlap most with its top terms.
TOPIC_NAME_KEYWORDS <- list(
  app = c("app", "login", "update", "android", "biometric", "application", "iphone", "crash"),
  fees = c("fee", "fees", "monthly", "charges", "statement", "increase", "charged"),
  service = c("branch", "call", "centre", "support", "consultant", "queue", "agent", "service"),
  payments = c("card", "tap", "payment", "payments", "instant", "till", "transfer", "declined"),
  rewards = c("cashback", "rewards", "points", "boost", "vouchers", "paid"),
  security = c("fraud", "scam", "security", "suspicious", "blocked", "transaction", "pin")
)

#' Name topics from their most relevant terms
#'
#' Each topic is assigned to an aspect group (the aspect whose keywords
#' overlap most with its top terms) and given a descriptive label made of the
#' group and the two most relevant terms that are not the group keywords.
#' Several topics may share a group (e.g. two app sub-themes).
#'
#' @param relevance Output of [topic_relevance()] (rows ordered by relevance).
#' @return Tibble with `topic`, `topic_group` and `topic_label`.
name_topics <- function(relevance) {
  relevance |>
    dplyr::arrange(.data$topic, dplyr::desc(.data$relevance)) |>
    dplyr::group_by(.data$topic) |>
    dplyr::summarise(
      topic_group = {
        sc <- vapply(TOPIC_NAME_KEYWORDS, function(k) sum(.data$term %in% k), numeric(1))
        names(sc)[which.max(sc)]
      },
      topic_label = paste0(dplyr::cur_group()$topic, ": ", topic_group, " (",
                           paste(utils::head(setdiff(.data$term, TOPIC_NAME_KEYWORDS[[topic_group]]), 2),
                                 collapse = ", "), ")"),
      .groups = "drop")
}

#' Assemble the final analysis table
#'
#' Labelled tweets keep their annotated label; unlabelled tweets receive the
#' deployed model's prediction. Topics come from the LDA dominant topic.
#'
#' @param tweets Full corpus.
#' @param deployed Tibble with `tweet_id` and `sentiment_pred` for all tweets.
#' @param dom Output of [dominant_topics()].
#' @param topic_names Output of [name_topics()].
#' @return The corpus with `sentiment_final`, `topic`, `topic_group`,
#'   `topic_label` and `period`.
assemble_analysis <- function(tweets, deployed, dom, topic_names) {
  tweets |>
    dplyr::left_join(deployed, by = "tweet_id") |>
    dplyr::left_join(dom, by = "tweet_id") |>
    dplyr::left_join(topic_names, by = "topic") |>
    dplyr::mutate(
      sentiment_final = factor(ifelse(.data$labelled, as.character(.data$label),
                                      as.character(.data$sentiment_pred)),
                               levels = SENTIMENT_LEVELS),
      topic_group = ifelse(is.na(.data$topic_group), "unassigned", .data$topic_group),
      period = cut(.data$date,
                   breaks = as.Date(c("2025-01-01", "2025-06-15", "2025-07-20",
                                      "2025-09-01", "2025-10-15", "2026-01-01")),
                   labels = c("launch", "v2.0 bug", "post-fix", "fee increase", "cashback boost"),
                   right = FALSE)
    )
}

#' Interrupted time series for daily negativity of a topic
#'
#' Quasi-binomial segmented regression for the daily proportion \eqn{p_t} of
#' negative tweets:
#' \deqn{\mathrm{logit}\,p_t = \beta_0 + \beta_1 t + \beta_2 D_{1t} + \beta_3 (t-T_1)D_{1t}
#'   + \beta_4 D_{2t} + \beta_5 (t-T_2) D_{2t},}
#' where \eqn{D_{1t} = 1\{t \ge T_1\}} (release) and
#' \eqn{D_{2t} = 1\{t \ge T_2\}} (hot-fix). \eqn{\beta_2, \beta_4} are level
#' changes and \eqn{\beta_3, \beta_5} slope changes. The quasi-binomial family
#' estimates a dispersion parameter \eqn{\phi} to allow for overdispersion.
#'
#' @param analysis Output of [assemble_analysis()].
#' @param group Topic group to analyse (or `NULL` for all tweets).
#' @param t1,t2 Breakpoint dates.
#' @return A list with the `glm` fit, the daily data with fitted values,
#'   and a coefficient tibble.
interrupted_time_series <- function(analysis, group = "app",
                                    t1 = as.Date("2025-06-15"), t2 = as.Date("2025-07-20")) {
  dd <- analysis
  if (!is.null(group)) dd <- dplyr::filter(dd, .data$topic_group == .env$group)
  daily <- dd |>
    dplyr::group_by(.data$date) |>
    dplyr::summarise(neg = sum(.data$sentiment_final == "negative"), n = dplyr::n(),
                     .groups = "drop") |>
    dplyr::mutate(t = as.numeric(.data$date - min(.data$date)) / 30,
                  d1 = as.numeric(.data$date >= t1),
                  s1 = .data$d1 * as.numeric(.data$date - t1) / 30,
                  d2 = as.numeric(.data$date >= t2),
                  s2 = .data$d2 * as.numeric(.data$date - t2) / 30)
  fit <- stats::glm(cbind(neg, n - neg) ~ t + d1 + s1 + d2 + s2,
                    family = stats::quasibinomial(), data = daily)
  daily$fitted <- stats::fitted(fit)
  co <- summary(fit)$coefficients
  list(fit = fit, daily = daily,
       coefficients = tibble::tibble(term = rownames(co), estimate = co[, 1],
                                     std_error = co[, 2], t_value = co[, 3],
                                     p_value = co[, 4]),
       dispersion = summary(fit)$dispersion)
}

#' Multinomial logit model of sentiment drivers
#'
#' \deqn{\log\frac{P(Y=c \mid x)}{P(Y=\text{neutral} \mid x)} = \alpha_c + x^\top\beta_c,
#'   \quad c \in \{\text{negative}, \text{positive}\},}
#' so \eqn{\exp(\beta_{cj})} is a relative risk ratio (RRR).
#'
#' @param analysis Output of [assemble_analysis()].
#' @return A list with the `multinom` fit and a tidy coefficient tibble with
#'   RRRs and Wald 95% intervals.
sentiment_drivers <- function(analysis) {
  dd <- dplyr::filter(analysis, .data$topic_group != "unassigned") |>
    dplyr::mutate(y = stats::relevel(.data$sentiment_final, ref = "neutral"),
                  topic_group = stats::relevel(factor(.data$topic_group), ref = "service"),
                  segment = stats::relevel(factor(.data$segment), ref = "retail"),
                  channel = stats::relevel(factor(.data$channel), ref = "ios"),
                  period = factor(.data$period))
  fit <- nnet::multinom(y ~ topic_group + segment + channel + period, data = dd,
                        trace = FALSE, maxit = 500)
  est <- summary(fit)$coefficients
  se <- summary(fit)$standard.errors
  tidy <- purrr::map_dfr(rownames(est), function(cls) {
    tibble::tibble(class = cls, term = colnames(est), estimate = est[cls, ],
                   std_error = se[cls, ])
  }) |>
    dplyr::mutate(rrr = exp(.data$estimate),
                  lower = exp(.data$estimate - 1.96 * .data$std_error),
                  upper = exp(.data$estimate + 1.96 * .data$std_error),
                  z = .data$estimate / .data$std_error,
                  p_value = 2 * stats::pnorm(-abs(.data$z)))
  list(fit = fit, coefficients = tidy, n = nrow(dd))
}

#' Negative binomial model of engagement
#'
#' \deqn{L_d \sim \mathrm{NB}(\mu_d, \theta),\quad \mathrm{Var}(L_d) = \mu_d + \mu_d^2/\theta,\quad
#'   \log\mu_d = \gamma_0 + \gamma^\top x_d,}
#' so \eqn{\exp(\gamma_j)} is an incidence rate ratio (IRR). Compared with a
#' Poisson GLM by a likelihood-ratio test of \eqn{\theta = \infty} (boundary,
#' so the p-value is halved).
#'
#' @param analysis Output of [assemble_analysis()].
#' @return A list with the NB and Poisson fits, a coefficient tibble with IRRs,
#'   `theta`, and the boundary-corrected LR test p-value.
engagement_model <- function(analysis) {
  dd <- dplyr::mutate(analysis, sentiment_final = stats::relevel(.data$sentiment_final, ref = "neutral"),
                      log_followers = log1p(.data$followers))
  nb <- MASS::glm.nb(likes ~ sentiment_final + log_followers + channel, data = dd)
  po <- stats::glm(likes ~ sentiment_final + log_followers + channel, family = stats::poisson(), data = dd)
  lr <- 2 * (as.numeric(stats::logLik(nb)) - as.numeric(stats::logLik(po)))
  co <- summary(nb)$coefficients
  list(nb = nb, poisson = po, theta = nb$theta, lr_stat = lr,
       lr_p = 0.5 * stats::pchisq(lr, df = 1, lower.tail = FALSE),
       coefficients = tibble::tibble(term = rownames(co), estimate = co[, 1],
                                     std_error = co[, 2],
                                     irr = exp(co[, 1]),
                                     lower = exp(co[, 1] - 1.96 * co[, 2]),
                                     upper = exp(co[, 1] + 1.96 * co[, 2]),
                                     p_value = co[, 4]))
}

#' Volume-negativity priority matrix
#'
#' For topic \eqn{k}: share of volume \eqn{v_k}, negative rate \eqn{q_k} with a
#' Wilson 95% interval, mean likes of negative tweets, and a priority score
#' \eqn{v_k q_k} = the share of *all* tweets that are negative about topic
#' \eqn{k}.
#'
#' @param analysis Output of [assemble_analysis()].
#' @return Tibble with one row per topic.
priority_matrix <- function(analysis) {
  wilson <- function(x, n, z = 1.96) {
    p <- x / n
    centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
    half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
    cbind(centre - half, centre + half)
  }
  out <- analysis |>
    dplyr::filter(.data$topic_group != "unassigned") |>
    dplyr::group_by(.data$topic_group) |>
    dplyr::summarise(n = dplyr::n(),
                     neg = sum(.data$sentiment_final == "negative"),
                     mean_likes_neg = mean(.data$likes[.data$sentiment_final == "negative"]),
                     .groups = "drop") |>
    dplyr::mutate(volume_share = .data$n / sum(.data$n),
                  neg_rate = .data$neg / .data$n,
                  priority = .data$volume_share * .data$neg_rate)
  ci <- wilson(out$neg, out$n)
  out$neg_lower <- ci[, 1]; out$neg_upper <- ci[, 2]
  dplyr::arrange(out, dplyr::desc(.data$priority))
}

#' Channel comparison for app negativity in the bug window
#'
#' Log odds ratio of negativity on Android versus iOS among app tweets
#' during the v2.0 bug window, with a Wald interval
#' \eqn{\log\widehat{OR} \pm 1.96\sqrt{1/a+1/b+1/c+1/d}}.
#'
#' @param analysis Output of [assemble_analysis()].
#' @return One-row tibble with the 2x2 counts, odds ratio and interval.
channel_odds_ratio <- function(analysis) {
  dd <- dplyr::filter(analysis, .data$topic_group == "app", .data$period == "v2.0 bug",
                      .data$channel %in% c("android", "ios"))
  a <- sum(dd$channel == "android" & dd$sentiment_final == "negative")
  b <- sum(dd$channel == "android" & dd$sentiment_final != "negative")
  c <- sum(dd$channel == "ios" & dd$sentiment_final == "negative")
  d <- sum(dd$channel == "ios" & dd$sentiment_final != "negative")
  lor <- log((a + 0.5) * (d + 0.5) / ((b + 0.5) * (c + 0.5)))
  se <- sqrt(1 / (a + 0.5) + 1 / (b + 0.5) + 1 / (c + 0.5) + 1 / (d + 0.5))
  tibble::tibble(android_neg = a, android_other = b, ios_neg = c, ios_other = d,
                 odds_ratio = exp(lor), lower = exp(lor - 1.96 * se), upper = exp(lor + 1.96 * se))
}
