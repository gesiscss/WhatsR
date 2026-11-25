test_that("location map retains all points and stable sender colours", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 0:2 * 60,
    Location = c("https://maps.google.com/?q=52.5,13.4", "https://maps.google.com/?q=48.1,11.5", "https://maps.google.com/?q=50.1,8.6")
  )
  all_points <- plot_locations(chat, return_data = TRUE)
  selected <- plot_locations(chat, names = c("Bob", "Carol"), return_data = TRUE)
  expect_equal(nrow(all_points), 3)
  expect_equal(nrow(selected), 2)
  expect_identical(all_points$color[all_points$Sender == "Bob"], selected$color[selected$Sender == "Bob"])
})

test_that("location map has a concise accessible report title", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  map <- plot_locations(chat)
  controls <- Filter(function(call) identical(call$method, "addControl"), map$x$calls)
  expect_length(controls, 1)
  expect_true(any(grepl("Shared locations", unlist(controls[[1]]$args), fixed = TRUE)))
})

test_that("location tiles use the OSM policy URL and visible attribution", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  map <- plot_locations(chat)
  tiles <- Filter(function(call) identical(call$method, "addTiles"), map$x$calls)
  expect_length(tiles, 1)
  expect_identical(tiles[[1]]$args[[1]], "https://tile.openstreetmap.org/{z}/{x}/{y}.png")
  expect_match(tiles[[1]]$args[[4]]$attribution, "openstreetmap.org/copyright", fixed = TRUE)
})
