#' Plot a mood relationship with another variable
#'
#' Creates a scatter plot showing the relationship between mood and a
#' selected numeric variable.
#'
#' @param data A data frame containing mood tracking data.
#' @param x A character string naming the numeric column to compare with mood.
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   date = c("2026-04-01", "2026-04-02", "2026-04-03"),
#'   mood = c(7, 5, 8),
#'   sleep_hours = c(7.5, 6, 8)
#' )
#' plot_mood_correlations(df, x = "sleep_hours")
plot_mood_correlations <- function(data, x) {
  data <- clean_mood_data(data)

  if (!is.character(x) || length(x) != 1) {
    stop("`x` must be a single character string.")
  }

  if (!x %in% names(data)) {
    stop("Column `", x, "` not found in data.")
  }

  if (!is.numeric(data[[x]])) {
    stop("Column `", x, "` must be numeric.")
  }

  ggplot2::ggplot(data, ggplot2::aes(x = .data[[x]], y = mood)) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth(method = "lm", se = FALSE) +
    ggplot2::labs(
      title = paste("Mood vs", x),
      x = x,
      y = "Mood score"
    ) +
    ggplot2::theme_minimal()
}
