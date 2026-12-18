# Keep the inputs independent of create_chatlog() and the external release tests.
parse_example <- function(records, ...) {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeBin(charToRaw(paste(enc2utf8(records), collapse = "\r\n")), path)
  parse_chat(path, tz = "UTC", rpnl = "\n", ...)
}

test_that("Android keeps quoted timestamps and recognizes both senders' timer notices", {
  chat <- parse_example(c(
    "11/30/26, 01:14 - Alice: Notes\n\n06.12.26, 18:00 - Fixture: continuation",
    "11/30/26, 01:28 - Alice: Alice turned off disappearing messages. Change timer",
    "11/30/26, 01:42 - Bob: You turned off disappearing messages. Change timer",
    "11/30/26, 01:43 - Bob: Hi"
  ), language = "en-US")

  expect_identical(attr(chat, "detectedOS"), "android")
  expect_identical(chat$Message, c("Notes\n\n06.12.26, 18:00 - Fixture: continuation", NA, NA, "Hi"))
  expect_identical(which(!is.na(chat$SystemMessage)), 2:3)
  expect_true(all(chat$Sender[2:3] == "WhatsApp System Message"))
  expect_true(all(is.na(chat$Flat[2:3])))
})

test_that("iPhone exports preserve the same conversation across date and clock formats", {
  us <- parse_example(c(
    "[12/6/26, 23:59:51] Alice: Hello",
    "[12/7/26, 00:01:02] Bob: HTTPS://example.org"
  ), date_order = "mdy")
  uk <- parse_example(c(
    "[06/12/26, 11:59:51 PM] Alice: Hello",
    "[07/12/26, 12:01:02 AM] Bob: HTTPS://example.org"
  ), date_order = "dmy")

  expect_identical(attr(us, "detectedOS"), "ios")
  expect_identical(as.character(us$DateTime), c("2026-12-06 23:59:51", "2026-12-07 00:01:02"))
  expect_identical(us$DateTime, uk$DateTime)
  expect_identical(us$Message, uk$Message)
  expect_identical(us$URL_anon[[2]], "example.org")
})

test_that("group notices, mentions, attachments and locations stay on their original rows", {
  chat <- parse_example(c(
    "10.12.26, 10:15 - Du hast diese Gruppe erstellt",
    "10.12.26, 10:29 - Mara: @\u2068Alex\u2069 hello",
    "10.12.26, 15:31 - Alex: \u200eTrailList (Datei angeh\u00e4ngt)\nTrailList",
    "10.12.26, 17:30 - Jules: Sea\nStandort: https://maps.google.com/?q=48.0,12.0"
  ), language = "de-DE", date_order = "dmy")

  expect_identical(chat$Sender, c("WhatsApp System Message", "Mara", "Alex", "Jules"))
  expect_identical(which(!is.na(chat$SystemMessage)), 1L)
  expect_identical(chat$Mentions[[2]], "@Alex")
  expect_identical(as.character(chat$Media[3]), "TrailList")
  expect_identical(which(!is.na(chat$Location)), 4L)
  expect_identical(format(chat$DateTime, "%H:%M"), c("10:15", "10:29", "15:31", "17:30"))
})
