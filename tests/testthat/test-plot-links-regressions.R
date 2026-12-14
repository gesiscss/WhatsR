test_that("multiple selected links are accepted with domain shortening", {
  urls <- c("https://example.org/a", "https://other.org/b")
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC")
  )
  chat$URL <- as.list(urls)
  result <- plot_links(chat, link_vec = urls, plot = "bar", return_data = TRUE)
  expect_equal(sum(result$Freq), 2)
})

test_that("link bar data respects the plotted frequency threshold", {
  chat <- data.frame(
    Sender = rep("Alice", 3),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  chat$URL <- as.list(c("https://example.org/a", "https://example.org/b", "https://other.org/c"))
  result <- plot_links(chat, min_occur = 2, return_data = TRUE)
  expect_equal(nrow(result), 1)
  expect_equal(result$Freq, 2)
})

test_that("missing URLs inside a message do not corrupt sender alignment", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"))
  chat$URL <- list(c("https://example.org/a", NA_character_))
  result <- plot_links(chat, return_data = TRUE)
  expect_equal(sum(result$Freq), 1)
})

test_that("link plots reject an empty chat before flattening", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"))
  chat$URL <- list()
  expect_error(plot_links(chat), "No messages available")
})

test_that("link plots reject chats without selected links clearly", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$URL <- list(NA_character_)
  expect_error(plot_links(chat), "No links available")
})

test_that("link bar plots reject thresholds that remove every URL", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$URL <- list("https://example.org/a")
  expect_error(plot_links(chat, min_occur = 2, plot = "bar"), "No links available")
})

test_that("split link bars reject thresholds that remove every URL", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$URL <- list("https://example.org/a")
  expect_error(plot_links(chat, min_occur = 2, plot = "splitbar"), "No links available")
})
