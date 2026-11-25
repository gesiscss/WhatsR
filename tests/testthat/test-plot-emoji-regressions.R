test_that("emoji plotting restores dplyr options when it errors", {
  original <- getOption("dplyr.summarise.inform")
  on.exit(options(dplyr.summarise.inform = original), add = TRUE)
  options(dplyr.summarise.inform = TRUE)
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct(NA, tz = "UTC"))
  suppressWarnings(expect_error(plot_emoji(chat)))
  expect_identical(getOption("dplyr.summarise.inform"), TRUE)
})

test_that("cumulative emoji totals follow timestamps in unsorted chats", {
  chat <- data.frame(
    Sender = rep("Alice", 3),
    DateTime = as.POSIXct(c("2024-01-01 12:03", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  chat$Emoji <- list("😀", "😀", "😀")
  chat$EmojiDescriptions <- list("Grinning_Face", "Grinning_Face", "Grinning_Face")
  result <- plot_emoji(chat, plot = "cumsum", return_data = TRUE)
  expect_equal(as.numeric(result$Date), sort(as.numeric(chat$DateTime)))
  expect_equal(result$total, 1:3)
})

test_that("a selected emoji is found inside a multi-emoji message", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"))
  chat$Emoji <- list(c("😀", "😀"))
  chat$EmojiDescriptions <- list(c("Grinning_Face", "Grinning_Face"))
  result <- suppressWarnings(plot_emoji(chat, emoji_vec = "Grinning_Face", plot = "bar",
                                        font_family = "sans", return_data = TRUE))
  expect_equal(result$Freq, 2)
})

test_that("emoji heatmap uses hour-centered labels", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"))
  chat$Emoji <- list("😀")
  chat$EmojiDescriptions <- list("Grinning_Face")
  plot <- plot_emoji(chat, plot = "heatmap")
  scale <- plot$scales$get_scales("x")
  expect_equal(scale$breaks, seq(0, 22, by = 2))
  expect_identical(scale$labels, sprintf("%02d:00", seq(0, 22, by = 2)))
})

test_that("emoji plots reject an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"))
  chat$Emoji <- list()
  chat$EmojiDescriptions <- list()
  expect_error(plot_emoji(chat), "No messages available")
})

test_that("emoji plots reject chats without emoji clearly", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$Emoji <- list(NA_character_)
  chat$EmojiDescriptions <- list(NA_character_)
  expect_error(plot_emoji(chat), "No emoji available")
})

test_that("emoji bars reject thresholds that remove every glyph", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$Emoji <- list("😀")
  chat$EmojiDescriptions <- list("Grinning_Face")
  expect_error(plot_emoji(chat, min_occur = 2, plot = "bar"), "No emoji available")
})

test_that("split emoji bars reject thresholds that remove every glyph", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  chat$Emoji <- list("😀")
  chat$EmojiDescriptions <- list("Grinning_Face")
  expect_error(plot_emoji(chat, min_occur = 2, plot = "splitbar"), "No emoji available")
})
