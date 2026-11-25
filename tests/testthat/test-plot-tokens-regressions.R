test_that("cumulative token counts recover after a missing message count", {
  chat <- data.frame(
    Sender = rep("Alice", 3),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
    TokCount = c(2, NA_real_, 3)
  )
  result <- plot_tokens(chat, plot = "cumsum", return_data = TRUE)
  expect_equal(result$total, c(2, 2, 5))
})

test_that("token modes keep data while improving their presentation", {
  chat <- data.frame(
    Sender = c("A very long participant name", "Bob", "Bob", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02", "2024-01-01 12:03"), tz = "UTC"),
    TokCount = c(2, 1, 2, 4)
  )
  bar <- plot_tokens(chat, plot = "bar")
  expect_s3_class(bar$coordinates, "CoordFlip")
  expect_identical(bar$theme$legend.position, "none")
  expect_equal(max(ggplot2::ggplot_build(bar)$data[[1]]$y), 7)
  box <- plot_tokens(chat, plot = "box")
  expect_s3_class(box$layers[[1]]$geom, "GeomBoxplot")
  expect_s3_class(box$coordinates, "CoordFlip")
  violin <- plot_tokens(chat, plot = "violin")
  expect_s3_class(violin$layers[[1]]$geom, "GeomViolin")
  expect_s3_class(violin$coordinates, "CoordFlip")
  running <- plot_tokens(chat, plot = "cumsum")
  expect_s3_class(running$layers[[1]]$geom, "GeomStep")
  expect_equal(sum(plot_tokens(chat, plot = "bar", return_data = TRUE)$TokCount), sum(chat$TokCount))
})

test_that("token plots reject an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), TokCount = numeric())
  expect_error(plot_tokens(chat), "No messages available")
})

test_that("token plots reject a selection with no token counts", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), TokCount = NA_real_)
  expect_error(plot_tokens(chat), "No token counts available")
})

test_that("violin plots reject groups without enough observations", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), TokCount = 2)
  expect_error(plot_tokens(chat, plot = "violin"), "at least two")
})
