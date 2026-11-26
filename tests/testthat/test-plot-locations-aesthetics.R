test_that("original location plot uses its historical sender palette", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 0:2 * 60,
    Location = c("https://maps.google.com/?q=52.5,13.4", "https://maps.google.com/?q=48.1,11.5", "https://maps.google.com/?q=50.1,8.6")
  )
  points <- plot_locations(chat, return_data = TRUE)
  expect_equal(nrow(points), 3)
  expect_identical(points$color, grDevices::rainbow(3))
})

test_that("original location plot keeps the built-in tile layer", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  map <- plot_locations(chat)
  expect_s3_class(map, "leaflet")
  methods <- vapply(map$x$calls, `[[`, character(1), "method")
  expect_identical(methods, c("addTiles", "addCircleMarkers", "addLegend"))
  expect_match(map$x$calls[[1]]$args[[1]], "tile.openstreetmap.org", fixed = TRUE)
})
