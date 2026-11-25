test_that("multiple shared locations fit the full map extent", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    Location = c("https://maps.google.com/?q=52.5,13.4", "https://maps.google.com/?q=48.1,11.5")
  )
  map <- plot_locations(chat)
  expect_s3_class(map, "leaflet")
  expect_equal(unlist(map$x$fitBounds[1:4]), c(48.1, 11.5, 52.5, 13.4))
})

test_that("a single shared location keeps the requested fixed zoom", {
  chat <- data.frame(
    Sender = "Alice",
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"),
    Location = "https://maps.google.com/?q=52.5,13.4"
  )
  map <- plot_locations(chat, mapzoom = 7)
  expect_s3_class(map, "leaflet")
  expect_equal(map$x$setView[[1]], c(52.5, 13.4))
  expect_equal(map$x$setView[[2]], 7)
})

test_that("locations fail clearly when no messages exist", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), Location = character())
  expect_error(plot_locations(chat), "No messages available")
})

test_that("locations fail clearly when no coordinates are present", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"), Location = NA_character_)
  expect_error(plot_locations(chat), "No valid locations")
})
