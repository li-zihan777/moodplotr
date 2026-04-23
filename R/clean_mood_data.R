#' Clean mood tracking data
#'
#' Cleans and validates a daily mood tracking data frame. This function
#' checks required columns, converts date columns, standardizes selected
#' categorical fields, and removes rows with missing key values.
#'
#' @param data A data frame containing mood tracking data.
#'
#' @return A cleaned data frame.
#' @export
#'
#' @examples
#' df <- data.frame(
#'   date = c("2026-04-01", "2026-04-02"),
#'   mood = c(7, 5),
#'   sleep_hours = c(7.5, 6)
#' )
#' clean_mood_data(df)
clean_mood_data <- function(data) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data.frame.")
  }

  required_cols <- c("date", "mood")
  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  data$date <- as.Date(data$date)

  if (any(is.na(data$date))) {
    stop("`date` contains invalid values that cannot be converted to Date.")
  }

  if (!is.numeric(data$mood)) {
    stop("`mood` must be numeric.")
  }

  data <- data[!is.na(data$mood), , drop = FALSE]

  if ("weather" %in% names(data)) {
    data$weather <- tolower(trimws(as.character(data$weather)))
    data$weather <- factor(data$weather)
  }

  if (!"weekday" %in% names(data)) {
    data$weekday <- weekdays(data$date)
  }

  weekday_levels <- c(
    "Monday", "Tuesday", "Wednesday", "Thursday",
    "Friday", "Saturday", "Sunday"
  )

  data$weekday <- factor(as.character(data$weekday), levels = weekday_levels)

  numeric_candidates <- c(
    "sleep_hours", "coffee_cups", "steps", "screen_time",
    "social_time", "exercise_min"
  )

  for (col in intersect(numeric_candidates, names(data))) {
    if (!is.numeric(data[[col]])) {
      suppressWarnings(data[[col]] <- as.numeric(data[[col]]))
    }
  }

  if ("sleep_hours" %in% names(data)) {
    data <- data[is.na(data$sleep_hours) | (data$sleep_hours >= 0 & data$sleep_hours <= 24), , drop = FALSE]
  }

  if ("coffee_cups" %in% names(data)) {
    data <- data[is.na(data$coffee_cups) | (data$coffee_cups >= 0 & data$coffee_cups <= 20), , drop = FALSE]
  }

  if ("mood" %in% names(data)) {
    data <- data[data$mood >= 1 & data$mood <= 10, , drop = FALSE]
  }

  rownames(data) <- NULL
  data
}
