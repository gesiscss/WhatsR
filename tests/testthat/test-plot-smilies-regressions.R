test_that("a smiley inside a multi-smiley message can be selected", {
  chat <- data.frame(
    Sender = "Alice",
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC")
  )
  chat$Smilies <- list(c(":)", ":D"))
  result <- plot_smilies(chat, smilie_vec = ":D", plot = "bar", return_data = TRUE)
  expect_identical(as.character(result$Smilies), ":D")
  expect_equal(result$Freq, 1)
})
