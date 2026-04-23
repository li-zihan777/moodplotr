set.seed(123)

n <- 30
date <- seq.Date(from = as.Date("2026-03-01"), by = "day", length.out = n)

sleep_hours <- round(stats::rnorm(n, mean = 7, sd = 1), 1)
sleep_hours[sleep_hours < 4] <- 4
sleep_hours[sleep_hours > 10] <- 10

coffee_cups <- sample(0:4, n, replace = TRUE)
steps <- sample(seq(3000, 12000, by = 500), n, replace = TRUE)
weather <- sample(c("sunny", "cloudy", "rainy"), n, replace = TRUE)
screen_time <- round(stats::rnorm(n, mean = 5.5, sd = 1.2), 1)
social_time <- round(stats::rnorm(n, mean = 1.5, sd = 0.8), 1)
exercise_min <- sample(c(0, 10, 20, 30, 45, 60), n, replace = TRUE)

mood <- 5 +
  0.35 * sleep_hours -
  0.12 * coffee_cups +
  0.00015 * steps -
  0.18 * screen_time +
  0.10 * social_time +
  0.02 * exercise_min +
  ifelse(weather == "sunny", 0.6, ifelse(weather == "rainy", -0.5, 0)) +
  stats::rnorm(n, 0, 0.7)

mood <- round(pmax(pmin(mood, 10), 1), 1)

daily_mood <- data.frame(
  date = date,
  mood = mood,
  sleep_hours = sleep_hours,
  coffee_cups = coffee_cups,
  steps = steps,
  weather = weather,
  screen_time = screen_time,
  social_time = social_time,
  exercise_min = exercise_min
)

usethis::use_data(daily_mood, overwrite = TRUE)
