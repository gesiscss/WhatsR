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
    expect_equal(plots[[name]]$data$hour, 2, info = name)
    expect_match(plots[[name]]$labels$subtitle, "Pacific/Honolulu", info = name)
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

test_that("a time zone override moves weekdays and hours without mutating the chat", {
  chat <- data.frame(Sender = c("A", "B"), TimeOrder = 1:2, TokCount = 1:2,
                     DateTime = as.POSIXct("2026-07-05 22:30:00", tz = "UTC") + c(0, 60))
  attr(chat, "tz") <- "Europe/Berlin"
  original <- chat
  local <- plot_messages(chat, plot = "heatmap")
  expect_match(local$labels$subtitle, "2026-07-06 00:30 to 2026-07-06 00:31 Europe/Berlin")
  expect_equal(as.character(local$data$day), "Monday")
  expect_equal(local$data$hour, 0)
  other <- plot_messages(chat, plot = "heatmap", tz = "America/New_York")
  expect_match(other$labels$subtitle, "America/New_York")
  expect_equal(as.character(other$data$day), "Sunday")
  expect_equal(other$data$hour, 18)
  expect_error(plot_messages(chat, tz = "Bad/Zone"), "OlsonNames")
  expect_identical(chat, original)
  attr(chat, "tz") <- NULL
  attr(chat$DateTime, "tzone") <- NULL
  expect_match(plot_messages(chat)$labels$subtitle, "22:30 to 2026-07-05 22:31 UTC")
})

test_that("changing the clock keeps reply durations across daylight saving", {
  chat <- data.frame(Sender = c("A", "B", "A"), TimeOrder = 1:3,
                     DateTime = as.POSIXct("2026-03-29 00:55:00", tz = "UTC") + c(0, 600, 900))
  replies <- plot_replytimes(chat, tz = "Europe/Berlin", return_data = TRUE)
  expect_equal(replies$ReactionTime, c(NA, 10, 5))
  expect_identical(format(replies$Starttime, "%H:%M"), c("01:55", "03:05", "03:10"))
})
