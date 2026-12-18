test_that("a folder resolves its real transcript alongside attachments", {
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  utils::unzip(test_path("fixtures", "chats", "ios-device-records.zip"), files = "107.txt", exdir = folder)
  transcript <- file.path(folder, "_chat.txt")
  expect_true(file.rename(file.path(folder, "107.txt"), transcript))
  writeLines("Attachment without a chat header", file.path(folder, "notes.txt"))
  dir.create(file.path(folder, "subdirectory.txt"))

  check_same_chat <- function(order = "dmy") {
    expected <- parse_chat(transcript, date_order = order)
    actual <- parse_chat(folder, date_order = order)
    attr(actual, "parsedAt") <- attr(expected, "parsedAt")
    expect_identical(actual, expected)
  }
  check_same_chat()

  android <- system.file("extdata", "examples", "englishandroid24h.txt", package = "WhatsR", mustWork = TRUE)
  expect_true(file.copy(android, folder))
  expect_error(parse_chat(folder), "Multiple possible exports")
  unlink(transcript)
  transcript <- file.path(folder, basename(android))
  check_same_chat("mdy")
  unlink(transcript)
  expect_error(parse_chat(folder), "No WhatsApp transcript")
})

test_that("ZIPs ignore ordinary attachments but reject competing transcripts", {
  skip_if(!nzchar(Sys.which("zip")), "zip executable unavailable")
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  archive <- file.path(root, "export.zip")
  add_file <- function(name, lines) {
    path <- file.path(root, name)
    writeLines(lines, path)
    expect_equal(utils::zip(archive, path, flags = "-jq"), 0L)
  }

  add_file("notes.txt", rep("Ordinary text attachment", 100))
  add_file("empty.txt", character())
  expect_error(parse_chat(archive), "No recognizable WhatsApp transcript")
  add_file("conversation.txt", c("1/29/18, 12:24 - Alice: Hi", "1/29/18, 12:25 - Bob: Hello"))
  expect_equal(parse_chat(archive)$Sender, c("Alice", "Bob"))

  # Neither more messages nor the standard iPhone filename should break a tie.
  add_file("attached.TXT", "1/29/18, 12:26 - Carol: Hi")
  expect_error(parse_chat(archive), "Multiple possible WhatsApp transcripts")
  add_file("_chat.txt", "[1/29/2026, 12:27:00] Dave: Hi")
  expect_error(parse_chat(archive), "Multiple possible WhatsApp transcripts")
})

test_that("archive-only export folders use the normal ZIP reader", {
  skip_if(!nzchar(Sys.which("zip")), "zip executable unavailable")
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  folder <- file.path(root, "export")
  dir.create(folder)
  utils::unzip(test_path("fixtures", "chats", "ios-device-records.zip"), files = "107.txt", exdir = root)
  archive <- file.path(folder, "original.zip")
  expect_equal(utils::zip(archive, file.path(root, "107.txt"), flags = "-jq"), 0L)
  writeLines("Export metadata", file.path(folder, "settings.txt"))
  expected <- parse_chat(archive, date_order = "dmy")
  actual <- parse_chat(folder, date_order = "dmy")
  attr(actual, "parsedAt") <- attr(expected, "parsedAt")
  expect_identical(actual, expected)
  expect_true(file.copy(archive, file.path(folder, "second.zip")))
  expect_error(parse_chat(folder), "Multiple possible exports")
})
