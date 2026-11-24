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
