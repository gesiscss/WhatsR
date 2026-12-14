test_that("blank messages preserve colon-bearing senders through consent filtering", {
  for (os in c("android", "ios")) {
    path <- tempfile(fileext = ".txt")
    on.exit(unlink(path), add = TRUE)
    headers <- if (os == "android") c("13/11/26, 10:00 - ", "13/11/26, 10:01 - ") else
      c("[13/11/26, 10:00:00] ", "[13/11/26, 10:01:00] ")
    writeLines(paste0(headers, c("Team:QA: I consent", "Team:QA: ")), path)
    result <- parse_chat(path, os = os, language = "english", date_order = "dmy",
                         consent = "I consent", anonymize = FALSE)
    expect_identical(result$Sender, rep("Team:QA", 2))
  }
})

test_that("Android retains uppercase links and filename whitespace", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("13/11/26, 10:00 - Alice: HTTPS://example.org/private?token=test",
               "13/11/26, 10:01 - Bob: Notes  With  Spaces.pdf (file attached)"), path)
  result <- parse_chat(path, language = "english", date_order = "dmy")
  expect_identical(result$URL[[1]], "HTTPS://example.org/private?token=test")
  expect_identical(result$URL_anon[[1]], "example.org")
  expect_identical(as.character(result$Media[2]), "Notes  With  Spaces.pdf")
})

test_that("both cumulative plots handle one message per sender", {
  data <- data.frame(Sender = c("Alice", "Bob", "WhatsApp System Message"),
                     DateTime = as.POSIXct("2026-11-13", tz = "UTC") + 1:3,
                     TokCount = c(2, 4, NA))
  for (plot in list(plot_messages, plot_tokens)) {
    expect_s3_class(plot(data, plot = "cumsum", names = "Alice"), "ggplot")
  }
  selected <- plot_messages(data, names = data$Sender, exclude_sm = TRUE, return_data = TRUE)
  expect_setequal(as.character(selected$Var1), c("Alice", "Bob"))
})

test_that("map legends escape sender names", {
  skip_if_not_installed("leaflet")
  data <- data.frame(Sender = "A & B", DateTime = as.POSIXct("2026-11-13", tz = "UTC"),
                     Location = "https://maps.google.com/?q=12.345678,9.876543")
  widget <- plot_locations(data)
  calls <- Filter(function(call) call$method == "addLegend", widget$x$calls)
  expect_identical(as.character(calls[[1]]$args[[1]]$labels), "A &amp; B")
})

test_that("the public direct parsers still accept custom attachment markers", {
  android <- parse_android("13.11.26, 10:00 - Alice: Notes.pdf  [attached]",
                           media_indicator = "\\[attached\\]", date_order = "dmy")
  ios <- parse_ios("[13.11.26, 10:00:00] Alice: <attached: Notes.pdf>",
                   media_indicator = "^<attached: ", date_order = "dmy")
  expect_identical(android$Sender, "Alice")
  expect_identical(ios$Sender, "Alice")
  expect_match(android$Media, "Notes.pdf", fixed = TRUE)
  expect_match(ios$Media, "Notes.pdf", fixed = TRUE)
})
