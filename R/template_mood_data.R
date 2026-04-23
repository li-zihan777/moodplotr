#' Create a template mood data frame
#'
#' Generates an empty template for daily mood tracking.
#'
#' @param n_days Number of rows to generate.
#' @param start_date Starting date for the template.
#'
#' @return A data frame template for mood tracking.
#' @export
#'
#' @examples
#' template_mood_data(7)
template_mood_data <- function(n_days = 7, start_date = Sys.Date()) {
  if (!is.numeric(n_days) || length(n_days) != 1 || n_days <= 0) {
    stop("`n_days` must be a positive number.")
  }

  dates <- seq.Date(from = as.Date(start_date), by = "day", length.out = n_days)

  data.frame(
    date = dates,
    mood = NA_real_,
    sleep_hours = NA_real_,
    coffee_cups = NA_real_,
    steps = NA_real_,
    weather = NA_character_,
    screen_time = NA_real_,
    social_time = NA_real_,
    exercise_min = NA_real_
  )
}
