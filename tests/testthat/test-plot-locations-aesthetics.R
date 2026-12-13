test_that("location palette stays consistent across sender selections", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 0:2 * 60,
    Location = c("https://maps.google.com/?q=52.5,13.4", "https://maps.google.com/?q=48.1,11.5", "https://maps.google.com/?q=50.1,8.6")
  )
  all <- plot_locations(chat, return_data = TRUE)
  selected <- plot_locations(chat, names = "Bob", return_data = TRUE)
  expect_equal(nrow(all), 3)
  expect_identical(all$color[all$Sender == "Bob"], selected$color)
})

test_that("location map uses detailed tiles and a concise title", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  map <- plot_locations(chat)
  methods <- vapply(map$x$calls, `[[`, character(1), "method")
  expect_identical(methods, c("addTiles", "addControl", "addCircleMarkers", "addLegend"))
  expect_identical(map$x$calls[[1]]$args[[1]], "https://tile.openstreetmap.org/{z}/{x}/{y}.png")
  expect_true("2024-01-01 00:00:00 UTC" %in% unlist(map$x$calls[[3]]$args))
  controls <- Filter(function(call) identical(call$method, "addControl"), map$x$calls)
  expect_length(controls, 1)
  expect_true(any(grepl("Shared locations", unlist(controls[[1]]$args), fixed = TRUE)))
})
