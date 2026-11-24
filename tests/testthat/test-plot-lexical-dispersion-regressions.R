test_that("lexical dispersion rejects an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), Flat = character())
  expect_error(plot_lexical_dispersion(chat), "No messages available")
})

test_that("lexical dispersion rejects filters with no messages", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), Flat = "hello")
  expect_error(plot_lexical_dispersion(chat, names = "Bob"), "No messages available")
})
