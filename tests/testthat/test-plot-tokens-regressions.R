test_that("cumulative token counts recover after a missing message count", {
  chat <- data.frame(
    Sender = rep("Alice", 3),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
    TokCount = c(2, NA_real_, 3)
  )
  result <- plot_tokens(chat, plot = "cumsum", return_data = TRUE)
  expect_equal(result$total, c(2, 2, 5))
})

test_that("token plots reject an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), TokCount = numeric())
  expect_error(plot_tokens(chat), "No messages available")
})

test_that("token plots reject a selection with no token counts", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), TokCount = NA_real_)
  expect_error(plot_tokens(chat), "No token counts available")
})

test_that("violin plots reject groups without enough observations", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), TokCount = 2)
  expect_error(plot_tokens(chat, plot = "violin"), "at least two")
})
