#' Plot mood by weekday
#'
#' Shows the distribution of mood scores across weekdays.
#'
#' @param data A data frame containing mood tracking data.
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   date = c("2026-04-01", "2026-04-02", "2026-04-03"),
#'   mood = c(7, 5, 8)
#' )
#' plot_mood_by_weekday(df)
plot_mood_by_weekday <- function(data) {
  data <- clean_mood_data(data)

  ggplot2::ggplot(data, ggplot2::aes(x = weekday, y = mood)) +
    ggplot2::geom_boxplot() +
    ggplot2::labs(
      title = "Mood by weekday",
      x = "Weekday",
      y = "Mood score"
    ) +
    ggplot2::theme_minimal()
}
