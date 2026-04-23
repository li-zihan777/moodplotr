#' Plot mood trend over time
#'
#' Draws a line plot of mood scores over time.
#'
#' @param data A data frame containing mood tracking data.
#' @param smooth Logical; if `TRUE`, adds a smooth trend line.
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   date = c("2026-04-01", "2026-04-02", "2026-04-03"),
#'   mood = c(7, 5, 8)
#' )
#' plot_mood_trend(df)
plot_mood_trend <- function(data, smooth = TRUE) {
  data <- clean_mood_data(data)

  p <- ggplot2::ggplot(data, ggplot2::aes(x = date, y = mood)) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::labs(
      title = "Mood trend over time",
      x = "Date",
      y = "Mood score"
    ) +
    ggplot2::theme_minimal()

  if (isTRUE(smooth)) {
    p <- p + ggplot2::geom_smooth(se = FALSE, method = "loess")
  }

  p
}
