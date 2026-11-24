test_that("message plots reject an empty chat clearly", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"))
  expect_error(plot_messages(chat), "No messages available")
})

test_that("message plots reject filters that select no messages", {
  chat <- data.frame(Sender = "Bob", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  expect_error(plot_messages(chat, names = "Alice"), "No messages available")
})
