test_that("names_col filters and labels token series using the chosen sender column", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    Sender_anon = c("Person_1", "Person_2"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    TokCount = c(2, 3),
    TimeOrder = c(1L, 2L)
  )
  result <- plot_tokens_over_time(chat, names = "Person_2", names_col = "Sender_anon", return_data = TRUE)
  expect_identical(as.character(result$Sender), "Person_2")
  expect_equal(result$TokCount, 3)
})

test_that("token timeline rejects an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), TokCount = numeric(), TimeOrder = numeric())
  expect_error(plot_tokens_over_time(chat), "No messages available")
})

test_that("token timeline rejects messages with no token counts", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), TokCount = NA_real_, TimeOrder = 1L)
  expect_error(plot_tokens_over_time(chat), "No token counts available")
})

test_that("token timeline orders selected rows by timestamp without relying on TimeOrder", {
  chat <- data.frame(
    Sender = c("Alice", "Alice", "Bob", "Alice", "Alice"),
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + c(3, 1, 0, 1, 2),
    TokCount = c(10, 20, 30, 40, 50)
  )
  chat$TimeOrder <- order(chat$DateTime)
  filtered <- tailor_chat(chat, names = "Alice")
  original <- filtered

  result <- plot_tokens_over_time(filtered, return_data = TRUE)
  expect_identical(result$TokCount, c(20, 40, 50, 10))
  expect_identical(result$DateTime, sort(filtered$DateTime))
  expect_identical(filtered, original)

  filtered$TimeOrder <- NULL
  expect_identical(plot_tokens_over_time(filtered, return_data = TRUE), result)
})
