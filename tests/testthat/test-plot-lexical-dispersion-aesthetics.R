test_that("lexical dispersion is report-ready without changing keyword positions", {
  chat <- data.frame(
    Sender = rep(c("Alice", "Bob"), each = 4),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + seq_len(8) * 3600,
    Flat = c("hello there", "other text", "hello world", "more text",
             "world is big", "hello again", "more world", "hello world")
  )
  p <- plot_lexical_dispersion(chat, keywords = c("hello", "world"))
  expect_s3_class(p, "ggplot")
  expect_identical(as.character(p$labels$title), "Keyword positions in the conversation")
  expect_identical(p$theme$plot.title$face, "bold")
  expect_identical(p$theme$strip.text.y.right$angle, 0)
  expect_match(as.character(p$labels$caption), "Each tick")
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 2)
  returned <- plot_lexical_dispersion(chat, keywords = c("hello", "world"), return_data = TRUE)
  expect_identical(returned, chat)
  custom <- plot_lexical_dispersion(chat, keywords = "hello", title = "Custom heading", xlab = "Custom position")
  expect_identical(as.character(custom$labels$title), "Custom heading")
  expect_identical(as.character(custom$labels$x), "Custom position")
})
