test_that("reply times follow timestamps rather than TimeOrder values", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct(c("2024-01-01 12:03", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  chat$TimeOrder <- order(chat$DateTime)
  result <- plot_replytimes(chat, plot = "box", return_data = TRUE)
  expect_identical(result$Sender, c("Bob", "Carol", "Alice"))
  expect_equal(as.numeric(result$ReactionTime), c(NA, 1, 1))
})
