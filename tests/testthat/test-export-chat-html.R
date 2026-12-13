test_that("HTML export escapes content, restores line breaks and orders messages", {
  start <- as.POSIXct("2024-02-01 10:00", tz = "UTC")
  chat <- data.frame(
    Sender = c("Alice", "Bob & Co", "WhatsApp System Message"),
    DateTime = start + c(120, 0, 0),
    Message = c("First line start_newline second line <script>alert(1)</script>",
                "Earlier message", "Joined")
  )
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  expect_equal(export_chat_html(chat, file, title = "<Chat>", outgoing = "Alice"),
               normalizePath(file))
  lines <- readLines(file, encoding = "UTF-8")
  expect_match(paste(lines, collapse = "\n"), "First line\nsecond line &lt;script&gt;alert(1)&lt;/script&gt;", fixed = TRUE)
  expect_true(any(grepl("Bob &amp; Co", lines, fixed = TRUE)))
  expect_true(any(grepl("<title>&lt;Chat&gt;</title>", lines, fixed = TRUE)))
  rows <- grep('class="entry', lines, value = TRUE)
  expect_identical(sub('^.*class="entry ([a-z]+)".*$', "\\1", rows),
                   c("incoming", "system", "outgoing"))
  expect_true(any(grepl("2024-02-01 10:00 \u2013 2024-02-01 10:02 UTC", lines, fixed = TRUE)))
  expect_false(any(grepl("on the right", lines, fixed = TRUE)))
  expect_error(export_chat_html(chat, file), "already exists")
  expect_equal(export_chat_html(chat, file, overwrite = TRUE, show_time_range = FALSE), normalizePath(file))
  expect_false(any(grepl('class="time-range"', readLines(file), fixed = TRUE)))
})

test_that("anonymous HTML does not emit original names, text, or metadata", {
  chat <- data.frame(
    Sender = c("Private Name", "WhatsApp System Message"),
    Sender_anon = c("Person_1", "WhatsApp System Message"),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 0:1,
    Message = c("Private text", "Private group title"),
    Media = c("private.jpg", NA),
    Media_anon = c("jpg", NA),
    Location = c("secret coordinates", NA)
  )
  chat$URL <- list("https://example.org/secretPath", NA)
  chat$URL_anon <- list("example.org", NA)
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  export_chat_html(chat, file, anonymize = TRUE)
  html <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "Person_1")
  expect_match(html, "example.org", fixed = TRUE)
  expect_match(html, "jpg", fixed = TRUE)
  expect_false(grepl("Private Name|Private text|Private group title|private.jpg|secretPath|coordinates", html))
})

test_that("HTML export accepts empty and anonymous-only parsed chats", {
  chat <- data.frame(Sender = "Person_1", DateTime = as.POSIXct("2024-01-01", tz = "UTC"))
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  export_chat_html(chat, file, outgoing = character(0))
  expect_true(any(grepl("Message text unavailable", readLines(file), fixed = TRUE)))
  chat$TokCount <- 12
  export_chat_html(chat, file, overwrite = TRUE)
  expect_true(any(grepl("[12 Tokens]", readLines(file), fixed = TRUE)))
  chat$TokCount <- 0
  export_chat_html(chat, file, overwrite = TRUE)
  expect_true(any(grepl("[0 Tokens]", readLines(file), fixed = TRUE)))
  export_chat_html(chat[FALSE, ], file, overwrite = TRUE)
  expect_true(any(grepl("No messages to display", readLines(file), fixed = TRUE)))
})
