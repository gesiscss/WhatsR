test_that("location map auto-fits distinct coordinates without losing markers", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    Location = c("https://maps.google.com/?q=52.5,13.4", "https://maps.google.com/?q=48.1,11.5")
  )
  map <- plot_locations(chat)
  expect_s3_class(map, "leaflet")
  expect_identical(vapply(map$x$calls, `[[`, character(1), "method"),
                   c("addTiles", "addControl", "addCircleMarkers", "addLegend"))
  expect_equal(unlist(map$x$fitBounds[1:4]), c(48.1, 11.5, 52.5, 13.4))
  points <- plot_locations(chat, return_data = TRUE)
  expect_identical(names(points), c("DateTime", "Sender", "Lat", "Lon", "color"))
  expect_equal(points$Lat, c(52.5, 48.1))
  expect_equal(points$Lon, c(13.4, 11.5))
})

test_that("one location retains mapzoom and the original tile backbone", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  map <- plot_locations(chat, mapzoom = 7)
  expect_equal(map$x$setView[[1]], c(52.5, 13.4))
  expect_equal(map$x$setView[[2]], 7)
  expect_null(map$x$fitBounds)
  expect_match(map$x$calls[[1]]$args[[1]], "tile.openstreetmap.org", fixed = TRUE)
})

test_that("locations parse valid coordinates without mismatching senders", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 0:2 * 60,
    Location = c("https://maps.google.com/?q=52.5,13.4",
                 "https://maps.google.com/?q=48.1,11.5 and https://maps.google.com/?q=50.1,8.6",
                 "https://maps.google.com/?hl=en&q=-37.5,144.9&z=17")
  )
  points <- plot_locations(chat, return_data = TRUE)
  expect_equal(nrow(points), 4)
  expect_identical(as.character(points$Sender), c("Alice", "Bob", "Bob", "Carol"))
  expect_equal(points$Lat, c(52.5, 48.1, 50.1, -37.5))
  expect_equal(points$Lon, c(13.4, 11.5, 8.6, 144.9))
  subset <- plot_locations(chat, names = c("Bob", "Carol"), return_data = TRUE)
  expect_identical(unique(points$color[points$Sender == "Bob"]),
                   unique(subset$color[subset$Sender == "Bob"]))
})

test_that("locations reject malformed or out-of-range coordinates", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 0:1 * 60,
    Location = c("https://maps.google.com/?q=95,200", "https://maps.google.com/?q=52.5,13.4")
  )
  expect_warning(points <- plot_locations(chat, return_data = TRUE), "invalid Google Maps")
  expect_equal(nrow(points), 1)
  expect_identical(as.character(points$Sender), "Bob")
  chat$Location[2] <- "https://maps.google.com/?q=bad"
  expect_error(plot_locations(chat), "No valid Google Maps coordinates")
})

test_that("location jitter is repeatable without changing the caller's RNG", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  set.seed(777)
  before <- .Random.seed
  a <- plot_locations(chat, jitter_value = 0.1, jitter_seed = 23, return_data = TRUE)
  expect_identical(.Random.seed, before)
  b <- plot_locations(chat, jitter_value = 0.1, jitter_seed = 23, return_data = TRUE)
  expect_identical(a, b)
  expect_false(isTRUE(all.equal(a$Lat, 52.5)))
})

test_that("location plotting rejects empty selections and invalid controls", {
  empty <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), Location = character())
  expect_error(plot_locations(empty), "No messages available")
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  expect_error(plot_locations(chat, names = "Bob"), "No messages available")
  expect_error(plot_locations(chat, mapzoom = NA_real_), "mapzoom")
  expect_error(plot_locations(chat, jitter_value = -1), "jitter_value")
})
