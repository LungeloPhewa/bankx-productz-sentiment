#' Shared utilities for the BankX Product Z sentiment project
#'
#' This script defines constants and small helper functions used by every
#' other script in `R/`. It contains no analysis code and has no side effects
#' other than defining objects, so it is safe to `source()` from anywhere.
#'
#' @keywords internal
NULL

#' Global seed used by every stochastic step in the project
#'
#' A single integer from which all task-specific seeds are derived. Changing
#' this value changes every random draw in the project, and nothing else.
PROJECT_SEED <- 20250201L

#' Sentiment classes, in a fixed order
#'
#' Keeping the factor levels fixed avoids silent re-ordering when different
#' functions build factors from character vectors.
SENTIMENT_LEVELS <- c("negative", "neutral", "positive")

#' Aspects (latent topics) of Product Z discussed by customers
ASPECT_LEVELS <- c("app", "fees", "service", "payments", "rewards", "security")

#' Key product events used in the simulation and in the event study
#'
#' @format A tibble with columns `event`, `start`, `end`.
PRODUCT_EVENTS <- tibble::tibble(
  event = c("Product Z launch", "App v2.0 release", "App v2.0.3 hot-fix",
            "Monthly fee increase", "Cashback boost"),
  start = as.Date(c("2025-02-01", "2025-06-15", "2025-07-20",
                    "2025-09-01", "2025-10-15")),
  end   = as.Date(c(NA, "2025-07-19", NA, NA, NA))
)

#' Derive a reproducible task-specific seed
#'
#' Combines `PROJECT_SEED` with a task label so that each task has its own
#' random-number stream. Adding a new task therefore never changes the draws
#' of an existing task.
#'
#' @param task A character string naming the task, e.g. `"simulate"`.
#' @return An integer seed.
#' @examples
#' task_seed("simulate")
task_seed <- function(task) {
  stopifnot(is.character(task), length(task) == 1L)
  bytes <- utf8ToInt(task)
  as.integer((PROJECT_SEED + sum(bytes * seq_along(bytes))) %% .Machine$integer.max)
}

#' Fix the random-number generator configuration
#'
#' Sets the RNG kind explicitly (the defaults can change between R versions)
#' and then sets the seed.
#'
#' @param seed Integer seed.
#' @return Invisibly, the seed.
set_rng <- function(seed) {
  RNGkind(kind = "Mersenne-Twister", normal.kind = "Inversion",
          sample.kind = "Rejection")
  set.seed(seed)
  invisible(seed)
}

#' Project ggplot2 theme
#'
#' @param base_size Base font size.
#' @return A ggplot2 theme object.
theme_bankx <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      plot.title.position = "plot",
      strip.text = ggplot2::element_text(face = "bold")
    )
}

#' Colour palette for the three sentiment classes
SENTIMENT_COLOURS <- c(negative = "#C0392B", neutral = "#7F8C8D",
                       positive = "#1E8449")

#' Format a number as a percentage string
#'
#' @param x Numeric vector of proportions.
#' @param digits Number of decimal places.
#' @return Character vector.
pct <- function(x, digits = 1) {
  sprintf(paste0("%.", digits, "f%%"), 100 * x)
}
