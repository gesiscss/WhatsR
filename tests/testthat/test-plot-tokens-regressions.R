test_that("cumulative token counts recover after a missing message count", {
  chat <- data.frame(
    Sender = rep("Alice", 3),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
    TokCount = c(2, NA_real_, 3)
  )
  result <- plot_tokens(chat, plot = "cumsum", return_data = TRUE)
  expect_equal(result$total, c(2, 2, 5))
})
