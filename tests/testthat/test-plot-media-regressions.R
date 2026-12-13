test_that("media types may be selected after filename shortening", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    Media = c("photo.jpg", "clip.mp4")
  )
  result <- plot_media(chat, media_vec = "jpg", plot = "bar", return_data = TRUE)
  expect_identical(as.character(result$Media), "jpg")
  expect_equal(result$Frequency, 1)
})

test_that("filename selections still work when grouping by media type", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    Media = c("photo.jpg", "clip.mp4")
  )
  result <- plot_media(chat, media_vec = "photo.jpg", return_data = TRUE)
  expect_identical(as.character(result$Media), "jpg")
})

test_that("missing media entries inside a message do not corrupt sender alignment", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"))
  chat$Media <- list(c("photo.jpg", NA_character_))
  result <- plot_media(chat, return_data = TRUE)
  expect_equal(sum(result$Frequency), 1)
})

test_that("cumulative media lines remain separate by sender", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02", "2024-01-01 12:03"), tz = "UTC"),
    Media = c("a.jpg", "b.jpg", "c.jpg", "d.jpg")
  )
  plot <- plot_media(chat, plot = "cumsum")
  lines <- ggplot2::ggplot_build(plot)$data[[1]]
  expect_equal(length(unique(lines$group)), 2)
})

test_that("media plots reject an empty chat before flattening", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), Media = character())
  expect_error(plot_media(chat), "No messages available")
})

test_that("media plots reject chats without attachments clearly", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), Media = NA_character_)
  expect_error(plot_media(chat), "No media available")
})

test_that("media bar rejects thresholds that remove every attachment", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), Media = "a.jpg")
  expect_error(plot_media(chat, min_occur = 2, plot = "bar"), "No media available")
})

test_that("split media bars reject thresholds that remove every attachment", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), Media = "a.jpg")
  expect_error(plot_media(chat, min_occur = 2, plot = "splitbar"), "No media available")
})

test_that("every media view works with extensions and the legacy flag cannot expose filenames", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Alice"),
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + 0:2,
    Media = c("private.photo.JPG", "private.video.mp4", "jpg")
  )

  for (mode in c("bar", "splitbar", "cumsum", "heatmap")) {
    expected <- plot_media(chat, plot = mode, return_data = TRUE)
    expect_warning(
      legacy <- plot_media(chat, plot = mode, return_data = TRUE, use_filetype = FALSE),
      "always use file extensions"
    )
    expect_identical(legacy, expected)
    if (mode != "heatmap") {
      expect_setequal(as.character(legacy$Media), c("jpg", "mp4"))
    }
  }
})
