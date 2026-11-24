test_that("multiple shared locations fit the full map extent", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    Location = c("https://maps.google.com/?q=52.5,13.4", "https://maps.google.com/?q=48.1,11.5")
  )
  map <- plot_locations(chat)
  bounds <- Filter(function(call) identical(call$method, "fitBounds"), map$x$calls)
  expect_length(bounds, 1)
  expect_equal(unlist(bounds[[1]]$args), c(11.5, 48.1, 13.4, 52.5))
})

test_that("a single shared location keeps the requested fixed zoom", {
  chat <- data.frame(
    Sender = "Alice",
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"),
    Location = "https://maps.google.com/?q=52.5,13.4"
  )
  map <- plot_locations(chat, mapzoom = 7)
  views <- Filter(function(call) identical(call$method, "setView"), map$x$calls)
  expect_length(views, 1)
  expect_equal(unlist(views[[1]]$args), c(13.4, 52.5, 7))
})

test_that("locations fail clearly when no messages exist", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), Location = character())
  expect_error(plot_locations(chat), "No messages available")
})

test_that("locations fail clearly when no coordinates are present", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC"), Location = NA_character_)
  expect_error(plot_locations(chat), "No valid locations")
})
