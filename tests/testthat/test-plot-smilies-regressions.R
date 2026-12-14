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

test_that("bar return_data includes only smileys meeting the frequency threshold", {
  chat <- data.frame(
    Sender = rep("Alice", 3),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  chat$Smilies <- list(":D", ":D", ":)")
  result <- plot_smilies(chat, plot = "bar", min_occur = 2, return_data = TRUE)
  expect_identical(as.character(result$Smilies), ":D")
  expect_equal(result$Freq, 2)
})

test_that("cumulative smiley totals follow timestamps in unsorted chats", {
  chat <- data.frame(
    Sender = rep("Alice", 3),
    DateTime = as.POSIXct(c("2024-01-01 12:03", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  chat$Smilies <- list(":D", ":D", ":D")
  result <- plot_smilies(chat, plot = "cumsum", return_data = TRUE)
  expect_equal(as.numeric(result$DateTime), sort(as.numeric(chat$DateTime)))
  expect_equal(result$Total, 1:3)
})

test_that("smiley plots reject an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"))
  chat$Smilies <- list()
  expect_error(plot_smilies(chat), "No messages available")
})

test_that("smiley plots reject selections without smilies", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$Smilies <- list(NA_character_)
  expect_error(plot_smilies(chat), "No smilies available")
})

test_that("smiley bars reject thresholds removing every smiley", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$Smilies <- list(":D")
  expect_error(plot_smilies(chat, min_occur = 2, plot = "bar"), "No smilies available")
})

test_that("split smiley bars reject thresholds removing every smiley", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$Smilies <- list(":D")
  expect_error(plot_smilies(chat, min_occur = 2, plot = "splitbar"), "No smilies available")
})
