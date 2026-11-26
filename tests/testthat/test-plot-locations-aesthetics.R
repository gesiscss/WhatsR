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
  expect_true(any(vapply(controls, function(control) {
    any(grepl("Shared locations", unlist(control$args), fixed = TRUE))
  }, logical(1))))
})

test_that("location map retains the original detailed Leaflet tile backbone", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  map <- plot_locations(chat)
  methods <- vapply(map$x$calls, `[[`, character(1), "method")
  expect_equal(sum(methods == "addTiles"), 1)
  expect_false("addGeoJSON" %in% methods)
  tiles <- map$x$calls[[which(methods == "addTiles")]]$args[[1]]
  expect_match(tiles, "tile.openstreetmap.org", fixed = TRUE)
})

test_that("location HTML export bundles code and never overwrites", {
  skip_if_not(nzchar(Sys.which("pandoc")))
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"),
                     Location = "https://maps.google.com/?q=52.5,13.4")
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  old_assets <- list.files(dirname(file), pattern = "^\\.whatsr-map-.*_files$", all.files = TRUE)
  map <- plot_locations(chat, output_file = file)
  expect_identical(list.files(dirname(file), pattern = "^\\.whatsr-map-.*_files$", all.files = TRUE), old_assets)
  expect_s3_class(map, "leaflet")
  expect_true(file.exists(file))
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "tile.openstreetmap.org", fixed = TRUE)
  expect_false(dir.exists(sub("\\.html$", "_files", file)))
  expect_error(plot_locations(chat, output_file = file), "already exists")
})
