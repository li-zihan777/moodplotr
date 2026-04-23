test_that("clean_mood_data returns a data frame", {
  df <- data.frame(
    date = c("2026-04-01", "2026-04-02"),
    mood = c(7, 5),
    sleep_hours = c(7.5, 6)
  )

  out <- clean_mood_data(df)

  expect_true(is.data.frame(out))
  expect_true(inherits(out$date, "Date"))
})

test_that("clean_mood_data checks required columns", {
  df <- data.frame(score = c(1, 2, 3))

  expect_error(clean_mood_data(df), "Missing required columns")
})

test_that("clean_mood_data filters mood outside 1 to 10", {
  df <- data.frame(
    date = c("2026-04-01", "2026-04-02", "2026-04-03"),
    mood = c(7, 12, 5)
  )

  out <- clean_mood_data(df)
  expect_equal(nrow(out), 2)
})
