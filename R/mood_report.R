#' Generate a simple mood report
#'
#' Produces a short text summary from mood tracking data.
#'
#' @param data A data frame containing mood tracking data.
#'
#' @return A character vector of summary sentences.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   date = c("2026-04-01", "2026-04-02", "2026-04-03"),
#'   mood = c(7, 5, 8),
#'   sleep_hours = c(7.5, 6, 8)
#' )
#' mood_report(df)
mood_report <- function(data) {
  data <- clean_mood_data(data)

  summary_df <- summarize_mood(data)

  lines <- c(
    paste0("You tracked ", summary_df$n_days, " days of mood data."),
    paste0("Your average mood score was ", round(summary_df$avg_mood, 2), ".")
  )

  if ("happiest_weekday" %in% names(summary_df)) {
    lines <- c(
      lines,
      paste0("You seemed happiest on ", summary_df$happiest_weekday, ".")
    )
  }

  if ("sleep_hours" %in% names(data)) {
    valid <- stats::complete.cases(data[, c("mood", "sleep_hours")])
    if (sum(valid) >= 3) {
      corr <- stats::cor(data$mood[valid], data$sleep_hours[valid])
      if (!is.na(corr)) {
        if (corr > 0.2) {
          lines <- c(lines, "More sleep was associated with better mood.")
        } else if (corr < -0.2) {
          lines <- c(lines, "More sleep was associated with lower mood in this data.")
        } else {
          lines <- c(lines, "Sleep and mood showed only a weak relationship.")
        }
      }
    }
  }

  if ("coffee_cups" %in% names(data)) {
    valid <- stats::complete.cases(data[, c("mood", "coffee_cups")])
    if (sum(valid) >= 3) {
      corr <- stats::cor(data$mood[valid], data$coffee_cups[valid])
      if (!is.na(corr)) {
        if (corr > 0.2) {
          lines <- c(lines, "Coffee intake was positively associated with mood.")
        } else if (corr < -0.2) {
          lines <- c(lines, "Coffee intake was negatively associated with mood.")
        }
      }
    }
  }

  lines
}
