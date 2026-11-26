test_that("original location map uses Leaflet tiles and its fixed first-point view", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    Location = c("https://maps.google.com/?q=52.5,13.4", "https://maps.google.com/?q=48.1,11.5")
  )
  map <- plot_locations(chat, mapzoom = 7)
  expect_s3_class(map, "leaflet")
  expect_identical(vapply(map$x$calls, `[[`, character(1), "method"),
                   c("addTiles", "addCircleMarkers", "addLegend"))
  expect_null(map$x$fitBounds)
  expect_equal(map$x$setView[[1]], c(52.5, 13.4))
  expect_equal(map$x$setView[[2]], 7)
  points <- plot_locations(chat, return_data = TRUE)
  expect_equal(nrow(points), 2)
  expect_equal(points$Lat, c(52.5, 48.1))
  expect_equal(points$Lon, c(13.4, 11.5))
})

test_that("original location map returns NA with a warning when none are present", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = NA_character_)
  expect_warning(result <- plot_locations(chat), "No locations in the format")
  expect_true(is.na(result))
})
