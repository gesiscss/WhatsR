test_that("splitbars reserve matching category slots and preserve full counts", {
  chat <- data.frame(
    Sender = c("Alice", "Alice", "Bob", "Bob"),
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + 0:3,
    Media = c("one.jpg", "two.png", "three.jpg", "four.mp4")
  )
  chat$Smilies <- list(":)", ":D", ":)", ":P")
  chat$URL <- list("https://a.org/1", "https://b.org/2", "https://a.org/3", "https://c.org/4")
  chat$EmojiDescriptions <- list("Grinning_Face", "Red_Heart", "Grinning_Face", "Thumbs_Up")
  chat$Emoji <- list("\U0001f600", "\u2764\ufe0f", "\U0001f600", "\U0001f44d")
  with_emoji_device({
    for (plot in list(plot_media, plot_smilies, plot_links, plot_emoji)) {
      p <- plot(chat, plot = "splitbar", top = 2)
      raw <- plot(chat, plot = "splitbar", top = 2, return_data = TRUE)
      bars <- ggplot2::ggplot_build(p)$data[[1]]
      expect_length(unique(round(bars$xmax - bars$xmin, 8)), 1)
      shared <- bars$fill[duplicated(bars$fill)]
      top <- sort(bars$x[bars$fill %in% shared])
      expect_equal(diff(top), 1)
      expect_equal(nrow(raw), 4)
      expect_equal(nrow(p$data), 3)
      expect_null(p$labels$caption)
      expect_equal(nrow(plot(chat, plot = "splitbar")$data), 4)
      expect_error(plot(chat, plot = "splitbar", min_occur = 2), "after min_occur")
      expect_error(plot(chat, plot = "splitbar", top = 2, min_occur = 2),
                   "either top or min_occur")
      expect_error(plot(chat, plot = "splitbar", top = 1.5), "positive whole number")
      expect_error(plot(chat, plot = "splitbar", top = 2, max_categories = 2),
                   "either top or max_categories")
    }
  })
})
