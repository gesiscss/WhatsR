test_that("Android parsing keeps inline timestamps and the final character", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  quoted <- "Quoted 01/29/18, 12:40 - Carol: hello"
  lines <- c(paste("01/29/18, 12:33 - Alice:", quoted),
             "  01/29/18, 12:45 - Bob: Goodbye!")
  for (line_ending in c("\n", "\r\n")) {
    writeChar(paste(lines, collapse = line_ending), path, eos = NULL, useBytes = TRUE)
    parsed <- parse_chat(path, language = "english", anonymize = FALSE)
    expect_identical(attr(parsed, "detectedOS"), "android")
    expect_identical(as.character(parsed$Sender), c("Alice", "Bob"))
    expect_identical(parsed$Message, c(quoted, "Goodbye!"))
  }
})

test_that("Smilies stay with their original message when rows are excluded", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  parse_smilies <- function(messages) {
    senders <- rep(c("Alice", "Bob"), length.out = length(messages))
    writeLines(paste0("1/28/26, 05:14 - ", senders, ": ", messages), path)
    parse_chat(path)$Smilies
  }

  # Equal match counts must still produce one list element per message.
  both <- parse_smilies(c(":) :D", ":( ;)"))
  expect_identical(both[2L], I(list(c(":(", ";)"))))
  expect_identical(both[1L], I(list(c(":)", ":D"))))
  expect_identical(parse_smilies(c(":) :D", ":( ;)", ":D :D")),
                   I(list(c(":)", ":D"), c(":(", ";)"), c(":D", ":D"))))
  expect_identical(parse_smilies(c(":)", ":D")), I(list(":)", ":D")))
  expect_identical(parse_smilies(c("Hello", ":D :D", ":(")),
                   I(list(NA, c(":D", ":D"), ":(")))
})

test_that("Android auto detection handles a single message without a final newline", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeChar("01/29/18, 12:33 - Alice: Hello!", path, eos = NULL, useBytes = TRUE)
  parsed <- parse_chat(path, language = "english", anonymize = FALSE)
  expect_identical(attr(parsed, "detectedOS"), "android")
  expect_identical(parsed$Message, "Hello!")
})

test_that("Android hour-specific rules do not shift 24-hour morning messages", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  clocks <- c("05:11", "06:01", "07:00", "17:11", "18:01")
  writeLines(paste0("3/19/22, ", clocks, " - Alice: Hello"), path)
  chat <- parse_chat(path)
  expect_identical(format(chat$DateTime, "%H:%M"), clocks)
  expect_equal(chat$TimeOrder, seq_along(clocks))

  writeLines("3/19/22, 5:11 - Alice: Hello", path)
  expect_identical(format(parse_chat(path)$DateTime, "%H:%M"), "05:11")

  # In the recorded Basque 12-hour layout only some hours carry a marker.
  writeLines(paste0("26/12/6, ", c("5:36", "6:09", "10:14 at night"),
                    " - Alice: Hello"), path)
  expect_identical(format(parse_chat(path)$DateTime, "%H:%M"),
                   c("17:36", "18:09", "22:14"))
})

test_that("export time zones preserve local clocks and apply the offset on each date", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeLines(c("01/29/24, 00:15 - Alice: Winter", "07/29/24, 00:15 - Alice: Summer"), path)
  expect_output(berlin <- parse_chat(path, verbose = TRUE), "Time zone: Europe/Berlin")
  expect_identical(attr(berlin, "tz"), "Europe/Berlin")
  expect_identical(format(berlin$DateTime, "%H:%M"), c("00:15", "00:15"))
  utc <- parse_chat(path, tz = "UTC")
  expect_equal(as.numeric(utc$DateTime) - as.numeric(berlin$DateTime), c(3600, 7200))
  expect_output(india <- parse_chat(path, tz = "Asia/Kolkata", verbose = TRUE), "Time zone: Asia/Kolkata")
  expect_identical(attr(india, "tz"), "Asia/Kolkata")
  expect_equal(as.numeric(utc$DateTime) - as.numeric(india$DateTime), rep(19800, 2))
  for (bad in list(NULL, "", NA_character_, "Europe/Unknown", c("UTC", "Europe/Berlin"))) {
    expect_error(parse_chat(path, tz = bad), "OlsonNames")
  }
})
