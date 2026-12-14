test_that("wordcloud retains words when none match stopwords", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"))
  chat$TokVec <- list(c("quokka", "quokka"))
  result <- plot_wordcloud(chat, min_occur = 1, return_data = TRUE)
  expect_identical(as.character(result$tokens), "quokka")
  expect_equal(result$freq, 2)
})

test_that("comparison wordcloud retains words when none match stopwords", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"))
  chat$TokVec <- list(c("quokka", "quokka"))
  result <- plot_wordcloud(chat, comparison = TRUE, min_occur = 1, return_data = TRUE)
  expect_identical(as.character(result$word), "quokka")
  expect_equal(result$freq, 2)
})

test_that("comparison wordcloud honors the system-message exclusion flag", {
  chat <- data.frame(
    Sender = c("Alice", "WhatsApp System Message"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC")
  )
  chat$TokVec <- list("quokka", "systemtoken")
  result <- plot_wordcloud(chat, comparison = TRUE, remove_stops = FALSE,
                           min_occur = 1, exclude_sm = FALSE, return_data = TRUE)
  expect_setequal(as.character(result$sender), c("Alice", "WhatsApp System Message"))
})

test_that("wordcloud rejects an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"))
  chat$TokVec <- list()
  expect_error(plot_wordcloud(chat), "No messages available")
})

test_that("wordcloud explains when no words pass the threshold", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$TokVec <- list("quokka")
  expect_error(plot_wordcloud(chat, min_occur = 2), "No words available")
})
