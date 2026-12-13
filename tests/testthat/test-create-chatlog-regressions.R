test_that("short generated chats keep system notices within the requested rows", {
  for (os in c("android", "ios")) {
    set.seed(49)
    messages <- create_chatlog(n_messages = 180, os = os, path = NA)
    expect_length(messages, 180)
    expect_false(anyNA(messages))
    expect_false(any(startsWith(messages, "NA")))
  }
})

test_that("German Android AM/PM chats retain chronological timestamps after parsing", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  set.seed(49)
  messages <- create_chatlog(os = "android", language = "german", time_format = "ampm",
                             startdate = "29.01.2024", enddate = "30.01.2024", path = NA)
  writeLines(enc2utf8(messages), path, useBytes = TRUE)
  parsed <- parse_chat(path, os = "android", language = "german", anonymize = FALSE)
  expect_equal(nrow(parsed), 250)
  expect_false(is.unsorted(parsed$DateTime))
})

test_that("short chats retain system-message coverage for each OS and language", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  rules <- read.csv(system.file("Languages.csv", package = "WhatsR"), encoding = "UTF-8")
  # System notice rules used by parse_chat; omit attachment and location rules.
  notice_columns <- c(2:3, 9:18, 21:25, 27:33, 35, 37:51)
  for (os in c("android", "ios")) {
    for (language in c("english", "german")) {
      set.seed(49)
      messages <- create_chatlog(n_messages = 180, os = os, language = language,
                                 startdate = "29.01.2024", enddate = "30.01.2024", path = NA)
      writeLines(enc2utf8(messages), path, useBytes = TRUE)
      parsed <- parse_chat(path, os = os, language = language, anonymize = FALSE)
      patterns <- unlist(rules[rules$Settings == paste0(language, os), notice_columns])
      patterns <- patterns[!patterns %in% c("^null$", "^DasnTestyo$")]
      notices <- na.omit(parsed$SystemMessage)

      recognized <- vapply(patterns, function(pattern) {
        any(stringi::stri_detect_regex(notices, pattern))
      }, logical(1))
      expect_identical(names(patterns)[!recognized], character(),
                       info = paste(os, language))
    }
  }
})

test_that("message limits reserve all system fixtures before allocating ordinary rows", {
  expect_error(create_chatlog(309, n_emoji = 80, n_links = 80, n_smilies = 80, path = NA),
               "must be at least 310")
  set.seed(49)
  messages <- create_chatlog(310, n_emoji = 80, n_links = 80, n_smilies = 80, path = NA)
  expect_length(messages, 310)
  expect_false(any(startsWith(messages, "NA")))
})

test_that("generator rejects invalid counts and options before allocating rows", {
  for (invalid in list(
    list(n_messages = 250.5, expected = "n_messages"),
    list(n_chatters = 2.5, expected = "n_chatters"),
    list(n_emoji = NA_real_, expected = "n_emoji"),
    list(n_diff_emoji = 99999, expected = "n_diff_emoji"),
    list(n_diff_smilies = 99999, expected = "n_diff_smilies"),
    list(n_diff_smilies = 0, expected = "n_diff_smilies"),
    list(n_sdp = -1, expected = "n_sdp"),
    list(media_excluded = NA, expected = "media_excluded"),
    list(language = c("german", "english"), expected = "language"),
    list(os = "windows", expected = "os"),
    list(time_format = "12h", expected = "time_format"),
    list(startdate = "31.02.2024", expected = "startdate"),
    list(enddate = "30.01.2024 trailing text", expected = "enddate"),
    list(startdate = "01.01.2024", enddate = "31.12.2023", expected = "startdate.*before"),
    list(chatname = "", expected = "chatname")
  )) {
    expect_error(do.call(create_chatlog, c(list(path = NA), invalid[names(invalid) != "expected"])),
                 invalid$expected)
  }
  expect_error(create_chatlog(path = tempfile()), "'path' must be an existing directory")
})

test_that("feature allocations match their counts and keep every requested chatter", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  counts <- function(messages, os) {
    writeLines(enc2utf8(messages), path, useBytes = TRUE)
    parsed <- parse_chat(path, os = os, language = "english", anonymize = FALSE)
    is_user <- parsed$Sender != "WhatsApp System Message"
    with_value <- function(column) sum(vapply(column, function(x) any(!is.na(x)), logical(1)))
    c(
      locations = sum(grepl("maps.google.com/?q=", messages, fixed = TRUE)),
      links = with_value(parsed$URL) - sum(grepl("maps.google.com/?q=", messages, fixed = TRUE)),
      emoji = with_value(parsed$Emoji),
      smilies = with_value(parsed$Smilies),
      media = with_value(parsed$Media),
      deleted = sum(grepl("deleted", na.omit(parsed$SystemMessage), fixed = TRUE)),
      sdp = sum(is_user & is.na(parsed$Message)),
      authors = length(unique(parsed$Sender[is_user]))
    )
  }

  for (os in c("android", "ios")) {
    generate <- function(...) {
      set.seed(49)
      create_chatlog(os = os, language = "english", n_chatters = 50, media_excluded = FALSE,
                     startdate = "29.01.2024", enddate = "30.01.2024", path = NA, ...)
    }
    fixtures <- counts(generate(n_locations = 0, n_links = 0, n_emoji = 0, n_diff_emoji = 0,
                                n_smilies = 0, n_diff_smilies = 0, n_media = 0, n_deleted = 0,
                                n_sdp = 0), os)
    features <- counts(generate(n_locations = 5, n_links = 8, n_emoji = 7, n_diff_emoji = 1,
                                n_smilies = 9, n_diff_smilies = 1, n_media = 6, n_deleted = 3,
                                n_sdp = 4), os)
    expect_equal(unname(fixtures["locations"]), 1)
    expect_equal(unname(fixtures["authors"]), 50)
    expect_equal(features - fixtures,
                 c(locations = 4, links = 8, emoji = 7, smilies = 9, media = 6,
                   deleted = 3, sdp = 4, authors = 0))
  }
})
