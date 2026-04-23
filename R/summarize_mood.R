#' Summarize mood tracking data
#'
#' Creates a compact summary of a mood tracking data set, including
#' averages and simple descriptive information.
#'
#' @param data A data frame containing mood tracking data.
#'
#' @return A one-row data frame with summary statistics.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   date = c("2026-04-01", "2026-04-02", "2026-04-03"),
#'   mood = c(7, 5, 8),
#'   sleep_hours = c(7.5, 6, 8)
#' )
#' summarize_mood(df)
summarize_mood <- function(data) {
  data <- clean_mood_data(data)

  out <- data.frame(
    n_days = nrow(data),
    avg_mood = mean(data$mood, na.rm = TRUE),
    min_mood = min(data$mood, na.rm = TRUE),
    max_mood = max(data$mood, na.rm = TRUE)
  )

  if ("sleep_hours" %in% names(data)) {
    out$avg_sleep_hours <- mean(data$sleep_hours, na.rm = TRUE)
  }

  if ("coffee_cups" %in% names(data)) {
    out$avg_coffee_cups <- mean(data$coffee_cups, na.rm = TRUE)
  }

  if ("steps" %in% names(data)) {
    out$avg_steps <- mean(data$steps, na.rm = TRUE)
  }

  if ("weather" %in% names(data)) {
    weather_tab <- sort(table(data$weather), decreasing = TRUE)
    out$most_common_weather <- names(weather_tab)[1]
  }

  weekday_mean <- stats::aggregate(mood ~ weekday, data = data, FUN = mean)
  weekday_mean <- weekday_mean[!is.na(weekday_mean$weekday), , drop = FALSE]

  if (nrow(weekday_mean) > 0) {
    happiest <- weekday_mean$weekday[which.max(weekday_mean$mood)]
    out$happiest_weekday <- as.character(happiest)
  }

  out
}
