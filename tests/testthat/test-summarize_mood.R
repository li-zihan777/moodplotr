test_that("summarize_mood returns summary values", {
  df <- data.frame(
    date = c("2026-04-01", "2026-04-02", "2026-04-03"),
    mood = c(7, 5, 8),
    sleep_hours = c(7.5, 6, 8)
  )

  out <- summarize_mood(df)

  expect_true(is.data.frame(out))
  expect_true("avg_mood" %in% names(out))
  expect_equal(out$n_days, 3)
})
