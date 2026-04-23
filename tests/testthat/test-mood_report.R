test_that("mood_report returns text output", {
  df <- data.frame(
    date = c("2026-04-01", "2026-04-02", "2026-04-03", "2026-04-04"),
    mood = c(7, 5, 8, 6),
    sleep_hours = c(7.5, 6, 8, 7),
    coffee_cups = c(2, 3, 1, 2)
  )

  out <- mood_report(df)

  expect_true(is.character(out))
  expect_true(length(out) >= 2)
})
