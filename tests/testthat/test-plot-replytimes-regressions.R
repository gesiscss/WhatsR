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

test_that("reply-time heatmap ignores the initial unanswered session", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  chat$TimeOrder <- order(chat$DateTime)
  result <- plot_replytimes(chat, plot = "heatmap", return_data = TRUE)
  expect_equal(result[["Median Reply time"]], 1)
})

test_that("reaction-time heatmap ignores the final unanswered session", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  chat$TimeOrder <- order(chat$DateTime)
  result <- plot_replytimes(chat, plot = "heatmap", type = "reactiontime", return_data = TRUE)
  expect_equal(result[["Median Reply time"]], 1)
})

test_that("a single message has no outgoing or incoming reply interval", {
  chat <- data.frame(
    Sender = "Alice",
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"),
    TimeOrder = 1L
  )
  result <- suppressWarnings(plot_replytimes(chat, plot = "box", return_data = TRUE))
  expect_equal(nrow(result), 1)
  expect_true(is.na(result$ReactionTime))
  expect_true(is.na(result$RepliedToAfter))
})
