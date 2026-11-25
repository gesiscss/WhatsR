test_that("hourly heatmap ticks coincide with the 24 tile centers", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Alice"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
    TokCount = c(2, 3, 1),
    TimeOrder = 1:3,
    Media = c("a.jpg", "b.jpg", "c.jpg")
  )
  chat$URL <- as.list(c("https://example.org/a", "https://example.org/b", "https://example.org/c"))
  chat$Smilies <- as.list(c(":)", ":D", ":)"))
  plots <- list(
    messages = plot_messages(chat, plot = "heatmap"),
    links = plot_links(chat, plot = "heatmap"),
    media = plot_media(chat, plot = "heatmap"),
    smilies = plot_smilies(chat, plot = "heatmap"),
    tokens = plot_tokens_over_time(chat, plot = "heatmap"),
    replies = plot_replytimes(chat, plot = "heatmap")
  )
  for (name in names(plots)) {
    scale <- plots[[name]]$scales$get_scales("x")
    hours <- if (name %in% c("messages", "tokens", "links", "media", "smilies")) seq(0, 22, by = 2) else 0:23
    expect_equal(scale$breaks, hours, info = name)
    expect_identical(scale$labels, sprintf("%02d:00", hours), info = name)
  }
})
