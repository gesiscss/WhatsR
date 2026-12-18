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

test_that("generated local timestamps survive daylight saving transitions", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  generate <- function(start, end, os, ...) {
    set.seed(49)
    create_chatlog(os = os, startdate = start, enddate = end, path = NA, ...)
  }
  check_day <- function(messages, date, zone) {
    writeLines(enc2utf8(messages), path, useBytes = TRUE)
    times <- parse_chat(path, tz = zone, date_order = "dmy")$DateTime
    expect_length(times, 250L)
    expect_false(anyNA(times))
    expect_false(is.unsorted(times))
    expect_true(all(format(times, "%d.%m.%Y", tz = zone) == date))
    format(times, "%H", tz = zone)
  }

  for (os in c("android", "ios")) {
    spring <- generate("29.03.2026", "30.03.2026", os)
    hours <- check_day(spring, "29.03.2026", "Europe/Berlin")
    expect_false("02" %in% hours)
    expect_true(all(c("01", "03") %in% hours))

    utc <- generate("29.03.2026", "30.03.2026", os, tz = "UTC")
    expect_true("02" %in% check_day(utc, "29.03.2026", "UTC"))

    fall <- generate("25.10.2026", "26.10.2026", os, tz = "Europe/Berlin")
    expect_true("02" %in% check_day(fall, "25.10.2026", "Europe/Berlin"))
  }
  group <- generate("08.03.2026", "09.03.2026", "android", tz = "America/New_York",
                    time_format = "ampm", chat_type = "group")
  expect_false("02" %in% check_day(group, "08.03.2026", "America/New_York"))
})

test_that("short chats retain system-message coverage for each OS and language", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  profiles <- whatsapp_language_table()
  for (os in c("android", "ios")) {
    for (language in c("english", "german")) {
      set.seed(49)
      messages <- create_chatlog(n_messages = 180, os = os, language = language,
                                 startdate = "29.01.2024", enddate = "30.01.2024", path = NA)
      writeLines(enc2utf8(messages), path, useBytes = TRUE)
      parsed <- parse_chat(path, os = os, language = language, anonymize = FALSE)
      locale <- c(english = "en-US", german = "de-DE")[[language]]
      profile <- profiles[profiles$Settings == paste0(locale, os), ]
      expect_equal(sum(!is.na(parsed$SystemMessage)),
                   nrow(profile_pairs(profile$ObservedSystem)) + 5L,
                   info = paste(os, language))
    }
  }
})

read_message_examples <- function() {
  path <- system.file("extdata", "generator", "ExampleMessages.csv", package = "WhatsR")
  utils::read.csv(path, fileEncoding = "UTF-8", colClasses = "character")
}

test_that("message limits reserve all fixtures before allocating ordinary rows", {
  profiles <- whatsapp_language_table()
  rules <- profile_pairs(profiles$ObservedSystem[profiles$Settings == "de-DEandroid"])
  required <- nrow(rules) + nrow(read_message_examples()) + 240L + 5L + 10L + 3L + 5L
  expect_error(create_chatlog(required - 1L, n_emoji = 80, n_links = 80, n_smilies = 80, path = NA),
               paste("must be at least", required))
  set.seed(49)
  messages <- create_chatlog(required, n_emoji = 80, n_links = 80, n_smilies = 80, path = NA)
  expect_length(messages, required)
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
    list(tz = "Unknown/Zone", expected = "tz"),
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

test_that("create_chatlog refuses to overwrite an existing export", {
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  target <- file.path(folder, "study.txt")
  writeLines("Original contents", target)

  expect_error(create_chatlog(path = folder, chatname = "study"), "study[.]txt.*already exists")
  expect_identical(readLines(target), "Original contents")
})

test_that("feature allocations match their counts and keep every requested chatter", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  counts <- function(messages, os) {
    writeLines(enc2utf8(messages), path, useBytes = TRUE)
    parsed <- parse_chat(path, os = os, language = "english", anonymize = FALSE)
    is_user <- parsed$Sender != "WhatsApp System Message"
    has_value <- function(column) vapply(column, function(x) any(!is.na(x)), logical(1))
    with_value <- function(column) sum(has_value(column))
    # A Unicode URL can contain emoji. Test the dedicated emoji allocation.
    non_link <- !has_value(parsed$URL)
    c(
      locations = sum(grepl("maps.google.com/?q=", messages, fixed = TRUE)),
      links = with_value(parsed$URL) - sum(grepl("maps.google.com/?q=", messages, fixed = TRUE)),
      emoji = with_value(parsed$Emoji[non_link]),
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
    expect_equal(unname(fixtures["locations"]), 0)
    expect_equal(unname(fixtures["authors"]), 50)
    expect_equal(features - fixtures,
                 c(locations = 5, links = 8, emoji = 7, smilies = 9, media = 6,
                   deleted = 3, sdp = 4, authors = 0))
  }
})

test_that("the diverse names and URLs can all occur in generated exports", {
  fixture <- function(file) {
    utils::read.csv(system.file("extdata", "generator", file, package = "WhatsR"),
                    fileEncoding = "UTF-8")$x
  }
  participants <- fixture("ExampleNames.csv")
  urls <- fixture("ExampleLinks.csv")
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  for (os in c("android", "ios")) {
    set.seed(2026L)
    messages <- create_chatlog(os = os, language = "english", n_messages = 750L,
                               n_chatters = length(participants), n_links = 600L,
                               n_emoji = 0L, n_locations = 0L, n_smilies = 0L,
                               n_media = 0L, n_sdp = 0L, n_deleted = 0L, path = NA)
    writeLines(messages, path, sep = if (os == "ios") "\r\n" else "\n", useBytes = TRUE)
    parsed <- parse_chat(path, anonymize = "add", language = "english", date_order = "mdy")
    expect_setequal(parsed$Sender[is.na(parsed$SystemMessage)], participants)
    extracted <- unlist(parsed$URL, use.names = FALSE)
    expect_setequal(extracted[!is.na(extracted)], urls)
    expect_equal(sum(vapply(parsed$URL, function(x) any(!is.na(x)), logical(1))), 600L, info = os)
    domain_of <- function(url) {
      occurrences <- unlist(Map(function(raw, private) private[which(raw == url)],
                                parsed$URL, parsed$URL_anon), use.names = FALSE)
      unique(occurrences)
    }
    expect_identical(domain_of("https://www.r-project.org:443/"), "r-project.org", info = os)
    expect_identical(domain_of("https://ja.wikipedia.org/wiki/\u6771\u4eac"), "wikipedia.org",
                     info = os)
    history <- "https://en.wikipedia.org/w/index.php?title=WhatsApp&action=history"
    expect_identical(domain_of(history), "wikipedia.org", info = os)
  }
})

test_that("multilingual and formatting examples survive feature and consent allocation", {
  examples <- read_message_examples()
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  consent <- "I consent to this generated chat."

  for (os in c("android", "ios")) {
    for (chat_type in list(NULL, "group")) {
      chatname <- paste(os, if (is.null(chat_type)) "individual" else chat_type, sep = "-")
      set.seed(619L)
      create_chatlog(os = os, language = "english", chat_type = chat_type,
                     n_chatters = 3L, consent = consent, n_consent = 3L,
                     path = folder, chatname = chatname)
      chat <- parse_chat(file.path(folder, paste0(chatname, ".txt")), anonymize = FALSE,
                         language = "english", date_order = "mdy", rpnl = "\n")
      expect_equal(nrow(chat), 250L)
      for (i in seq_len(nrow(examples))) {
        hit <- which(chat$Message == examples$Message[i])
        expect_equal(length(hit), 1L, info = examples$Case[i])
        expect_true(all(is.na(chat$SystemMessage[hit])), info = examples$Case[i])
      }
      expect_equal(sum(chat$Message == consent, na.rm = TRUE), 3L)
    }
  }
})

test_that("adjacent Lorem Ipsum sentences are separated by a space", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  set.seed(691L)
  messages <- create_chatlog(os = "android", language = "english", n_emoji = 0L,
                             n_links = 0L, n_locations = 0L, n_smilies = 0L,
                             n_sdp = 0L, n_media = 0L, n_deleted = 0L, path = NA)
  writeLines(messages, path, useBytes = TRUE)
  parsed <- parse_chat(path, anonymize = FALSE, language = "english", date_order = "mdy")
  filler <- parsed$Message[!is.na(parsed$Message) &
                            !parsed$Message %in% read_message_examples()$Message]
  expect_true(any(grepl("[.!?] [A-Z]", filler)))
  expect_false(any(grepl("[.!?][A-Z]", filler)))
})

test_that("a reserved example does not count as a matching consent post", {
  consent <- read_message_examples()$Message[1L]
  set.seed(619L)
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  messages <- create_chatlog(os = "android", language = "english",
                             consent = consent, n_consent = 1L, path = NA)
  writeLines(messages, path, useBytes = TRUE)
  parsed <- parse_chat(path, anonymize = FALSE, language = "english", date_order = "mdy")
  expect_equal(sum(parsed$Message == consent, na.rm = TRUE), 1L)
  expect_equal(sum(parsed$Message == paste0(consent, " "), na.rm = TRUE), 1L)
})
