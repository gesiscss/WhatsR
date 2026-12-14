test_that("hourly heatmap ticks coincide with the 24 tile centers", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Alice"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
    TokCount = c(2, 3, 1),
    TimeOrder = 1:3,
    Media = c("a.jpg", "b.jpg", "c.jpg")
  )
  chat$URL <- as.list(c("https://example.org/a", "https://example.org/b", "https://example.org/c"))
  chat$Emoji <- as.list(rep("\U0001f600", 3))
  chat$EmojiDescriptions <- as.list(rep("Grinning_Face", 3))
  attr(chat$DateTime, "tzone") <- "Pacific/Honolulu"
  chat$Smilies <- as.list(c(":)", ":D", ":)"))
  plots <- list(
    messages = plot_messages(chat, plot = "heatmap"),
    links = plot_links(chat, plot = "heatmap"),
    media = plot_media(chat, plot = "heatmap"),
    smilies = plot_smilies(chat, plot = "heatmap"),
    tokens = plot_tokens_over_time(chat, plot = "heatmap"),
    replies = plot_replytimes(chat, plot = "heatmap"),
    emoji = plot_emoji(chat, plot = "heatmap")
  )
  for (name in names(plots)) {
    scale <- plots[[name]]$scales$get_scales("x")
    hours <- seq(0, 22, by = 2)
    expect_equal(as.character(plots[[name]]$data$day), "Monday", info = name)
    expect_equal(plots[[name]]$data$hour, 12, info = name)
    expect_null(plots[[name]]$labels$caption, info = name)
    expect_equal(plots[[name]]$coordinates$ratio, 1, info = name)
    expect_equal(scale$breaks, hours, info = name)
    expect_identical(scale$labels, sprintf("%02d:00", hours), info = name)
  }
})

test_that("token and reply boxplots have group fills and black outlines", {
  chat <- data.frame(
    Sender = rep(c("Alice", "Bob"), 3),
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + seq(0, 300, by = 60),
    TokCount = 1:6,
    TimeOrder = 1:6
  )
  plots <- list(
    plot_tokens(chat, plot = "box"),
    plot_replytimes(chat, plot = "box", type = "replytime"),
    plot_replytimes(chat, plot = "box", type = "reactiontime")
  )
  for (plot in plots) {
    boxes <- ggplot2::ggplot_build(plot)$data[[1]]
    expect_length(unique(boxes$fill), 2)
    expect_identical(unique(boxes$colour), "black")
  }
})
