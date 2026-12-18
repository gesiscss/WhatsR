test_that("message plots reject an empty chat clearly", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"))
  expect_error(plot_messages(chat), "No messages available")
})

test_that("message plots reject filters that select no messages", {
  chat <- data.frame(Sender = "Bob", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  expect_error(plot_messages(chat, names = "Alice"), "No messages available")
})

test_that("message bar is horizontal, legible and avoids a duplicate legend", {
  chat <- data.frame(
    Sender = c("An exceptionally long participant name", "Bob", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  p <- plot_messages(chat, plot = "bar")
  expect_s3_class(p$coordinates, "CoordFlip")
  expect_identical(p$theme$legend.position, "none")
  expect_equal(sort(ggplot2::ggplot_build(p)$data[[1]]$y), c(1, 2))
  expect_identical(as.character(p$labels$y), "Messages")
})

test_that("message redesign retains pie, cumsum and sparse heatmap data", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Alice"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-02 13:00"), tz = "UTC")
  )
  counts <- plot_messages(chat, plot = "bar", return_data = TRUE)
  expect_equal(sum(counts$Freq), nrow(chat))
  expect_s3_class(plot_messages(chat, plot = "pie")$coordinates, "CoordPolar")
  expect_equal(max(plot_messages(chat, plot = "cumsum")$data$total), 2)
  expect_s3_class(plot_messages(chat, plot = "cumsum")$layers[[1]]$geom, "GeomStep")
  heat <- plot_messages(chat, plot = "heatmap")
  expect_equal(sum(heat$data[["Number of Messages"]]), nrow(chat))
  expect_equal(nrow(heat$data), 2)
  expect_false(any(heat$data[["Number of Messages"]] == 0))
  expect_equal(heat$scales$get_scales("x")$breaks, seq(0, 22, by = 2))
})

test_that("message counts omit unused sender levels after sender and date filters", {
  chat <- data.frame(
    Sender = factor(c("Person_1", "Person_1", "Person_2")),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-02 13:00"), tz = "UTC")
  )

  for (kind in c("bar", "pie", "cumsum")) {
    by_sender <- plot_messages(chat, plot = kind, names = "Person_1", return_data = TRUE)
    expect_identical(as.character(by_sender$Var1), "Person_1")
    expect_equal(by_sender$Freq, 2)

    by_date <- plot_messages(chat, plot = kind, starttime = "2024-01-02", return_data = TRUE)
    expect_identical(as.character(by_date$Var1), "Person_2")
    expect_equal(by_date$Freq, 1)
  }
})

test_that("sender colors stay stable when only some names are displayed", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC")
  )
  all <- plot_messages(chat, plot = "bar")
  subset <- plot_messages(chat, names = c("Bob", "Carol"), plot = "bar")
  all_colors <- ggplot2::ggplot_build(all)$plot$scales$get_scales("fill")$map(c("Bob", "Carol"))
  subset_colors <- ggplot2::ggplot_build(subset)$plot$scales$get_scales("fill")$map(c("Bob", "Carol"))
  expect_identical(all_colors, subset_colors)
})
