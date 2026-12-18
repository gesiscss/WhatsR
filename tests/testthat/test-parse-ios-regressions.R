test_that("iOS parsing splits hyphenated timestamps at message boundaries", {
  chat <- paste(
    "[01-29-2018, 23:33:00] Alice: Hello?",
    "Still here [01-29-2018, 23:35:00] in the same message",
    "  [01-29-2018, 23:45:01] Bob: Hello",
    sep = "\r\n"
  )

  parsed <- parse_ios(chat)
  expect_identical(parsed$Sender, c("Alice", "Bob"))
  expect_equal(parsed$DateTime, as.POSIXct(c("2018-01-29 23:33:00", "2018-01-29 23:45:01"), tz = "UTC"))
  expect_match(parsed$Message[1], "Still here [01-29-2018, 23:35:00] in the same message", fixed = TRUE)
  expect_identical(parsed$Message[2], "Hello")
})

test_that("parse_chat detects a hyphenated iOS export without system notices", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  lines <- c("[01-29-2018, 23:33:00] Alice: Hello?",
             " [01-29-2018, 23:45:01] Bob: Hello")

  for (n in seq_along(lines)) {
    writeLines(head(lines, n), path)
    parsed <- parse_chat(path, language = "english", anonymize = FALSE)
    expect_identical(as.character(parsed$Sender), head(c("Alice", "Bob"), n))
    expect_identical(parsed$Message, head(c("Hello?", "Hello"), n))
    expect_identical(parsed$SystemMessage, rep(NA_character_, n))
  }
})

test_that("iPhone exports handle missing and repeated Berlin clock times explicitly", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeLines(c("[31/03/2024, 02:15:00] Alice: Spring", "[27/10/2024, 02:15:00] Bob: Autumn"), path)
  expect_warning(chat <- parse_chat(path, date_order = "dmy"), "do not exist in Europe/Berlin")
  expect_identical(format(chat$DateTime, "%H:%M", tz = "UTC"), c(NA_character_, "01:15"))
  expect_no_warning(utc <- parse_chat(path, date_order = "dmy", tz = "UTC"))
  expect_identical(format(utc$DateTime, "%H:%M"), c("02:15", "02:15"))
})
