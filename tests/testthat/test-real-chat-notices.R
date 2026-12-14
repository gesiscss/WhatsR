# Android excerpts keep the original opening, the multiline message and its
# next record, and timer records from both participants. The HT-AND filenames
# identify their December 2026 source ZIPs. November cases retain all 9 timers.
# July 2025 iPhone excerpts retain all 10 missed calls, with the sender renamed.
test_that("real Android records retain message boundaries and both participants' timers", {
  dest <- tempfile()
  on.exit(unlink(dest, recursive = TRUE))
  utils::unzip(test_path("fixtures", "chats", "chat-notice-excerpts.zip"), exdir = dest)
  paths <- list.files(dest, "^(HT-AND-|november-android-)", full.names = TRUE)
  expect_length(paths, 86L)
  for (path in paths) {
    id <- basename(path)
    november <- startsWith(id, "november")
    d <- suppressWarnings(parse_chat(path, anonymize = FALSE, rpnl = "\n"))
    expected <- if (november) c(1L, 4:12) else c(1L, 4L, 5L, 6L, 9L)
    raw <- readLines(path, encoding = "UTF-8")
    # These are independently identified exported records, including the
    # empty line before the quoted timestamp. Compare the complete body.
    body <- sub("^.*? - [^:]+: ", "", raw[2L], perl = TRUE)
    expect_identical(d$Message[2L], paste(body, raw[3L], raw[4L], sep = "\n"), info = id)
    expect_false(any(d$Sender %in% "Fixture"), info = id)
    expect_equal(nrow(d), if (november) 12L else 9L, info = id)
    expect_identical(which(!is.na(d$SystemMessage)), expected, info = id)
    expect_true(all(d$Sender[expected] == "WhatsApp System Message"), info = id)
    expect_true(all(is.na(d$Message[expected])), info = id)
    expect_true(all(is.na(d$Flat[expected])), info = id)
  }
})

test_that("historical English and German iPhone missed calls are system records", {
  dest <- tempfile()
  on.exit(unlink(dest, recursive = TRUE))
  utils::unzip(test_path("fixtures", "chats", "chat-notice-excerpts.zip"), exdir = dest)
  for (language in c("English", "German")) {
    path <- file.path(dest, paste0("july-iphone-", language, ".txt"))
    d <- parse_chat(path, anonymize = FALSE, date_order = "dmy")
    bodies <- sub("^.*?\\] [^:]+: ", "", readLines(path, encoding = "UTF-8"), perl = TRUE)
    expect_length(bodies, 10L)
    expect_identical(strip_export_direction_marks(d$SystemMessage), strip_export_direction_marks(bodies))
    expect_true(all(d$Sender == "WhatsApp System Message"))
    expect_true(all(is.na(d$Message)))
    expect_true(all(is.na(d$Flat)))
  }
})

test_that("cropped Android transcripts keep the continuation and recognize all nine timers", {
  dest <- tempfile()
  on.exit(unlink(dest, recursive = TRUE))
  utils::unzip(test_path("fixtures", "chats", "chat-notice-excerpts.zip"), exdir = dest)
  for (locale in c(english = "en", german = "de")) {
    src <- file.path(dest, paste0("november-android-", locale, ".txt"))
    cropped <- file.path(dest, "cropped.txt")
    writeLines(readLines(src, encoding = "UTF-8")[-1L], cropped, useBytes = TRUE)
    d <- parse_chat(cropped, anonymize = FALSE)
    expect_equal(nrow(d), 11L)
    expect_match(d$Message[1L], "30/11/2026, 01:30 - Fixture: continuation", fixed = TRUE)
    expect_identical(which(!is.na(d$SystemMessage)), 3:11)
    expect_true(all(is.na(d$Message[3:11])))
  }
})

test_that("localized Android generator attributes peer timers to the named participant", {
  lines <- create_chatlog(os = "android", language = "de-DE", path = NA)
  body <- sub("^.*? - ", "", lines, perl = TRUE)
  peer <- grep(" hat die Nachrichtendauer aktualisiert| hat selbstlöschende Nachrichten deaktiviert",
               body, value = TRUE)
  expect_length(peer, 4L)
  author <- sub(": .*", "", peer)
  expect_true(all(startsWith(peer, paste0(author, ": ", author, " hat "))))
})
