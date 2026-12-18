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

test_that("heatmaps use the start of a reply and the end of the preceding streak", {
  # In Berlin, Bob starts replying on Monday at 23:59 and finishes on Tuesday at 00:01.
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Bob", "Carol"),
    DateTime = as.POSIXct("2024-01-01 22:57:00", tz = "UTC") + 60 * c(0, 2, 4, 8),
    TimeOrder = 1:4
  )

  for (measure in c("replytime", "reactiontime")) {
    result <- plot_replytimes(chat, plot = "heatmap", type = measure,
                              tz = "Europe/Berlin", return_data = TRUE)
    expect_equal(result[["Median Reply time"]][result$day == "Monday" & result$hour == 23], 2)
    expect_equal(result[["Median Reply time"]][result$day == "Tuesday" & result$hour == 0], 4)
  }
})

test_that("a single message cannot form a reply interval", {
  chat <- data.frame(
    Sender = "Alice",
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"),
    TimeOrder = 1L
  )
  expect_error(plot_replytimes(chat, plot = "box", return_data = TRUE), "No reply intervals available")
})

test_that("reply plots reject an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), TimeOrder = numeric())
  expect_error(plot_replytimes(chat), "No messages available")
})

test_that("reply plots reject filters that select no messages", {
  chat <- data.frame(Sender = "Bob", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), TimeOrder = 1L)
  expect_error(plot_replytimes(chat, names = c("Alice", "Carol")), "No messages available")
})
