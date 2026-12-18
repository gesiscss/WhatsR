test_that("a native Android group quote stays with its author", {
  chat <- parse_chat(test_path("fixtures", "chats", "group-android-de.txt"), anonymize = FALSE,
                     rpnl = "\n")
  expect_equal(nrow(chat), 12L)
  expect_identical(which(!is.na(chat$SystemMessage)), c(1:5, 7L, 9L))
  expect_identical(chat$Sender[8L], "Mara")
  expect_match(chat$Message[8L], "\n\n13.12.26, 14:05 - Friday walk:", fixed = TRUE)
  expect_identical(chat$Media[10L], "TrailList")
  expect_true(is.na(chat$Flat[10L]))
  expect_true(all(!is.na(chat$Location[11:12])))
})

test_that("a native iPhone group export classifies attributed and fallback notices", {
  chat <- parse_chat(test_path("fixtures", "chats", "group-ios-ur.txt"), date_order = "dmy",
                     anonymize = "add", rpnl = "\n")
  notices <- c(1:7, 10:12)
  expect_identical(which(!is.na(chat$SystemMessage)), notices)
  expect_true(all(chat$Sender[notices] == "WhatsApp System Message"))
  expect_true(all(is.na(chat$Message[notices]) & is.na(chat$Flat[notices])))
  expect_match(chat$SystemMessage[2L], "created the group", fixed = TRUE)
  expect_match(chat$Message[9L], "\nWhich day works best?", fixed = TRUE)
  expect_match(chat$Media[13L], "-TrailList$")
  expect_false(is.na(chat$Location[14L]))
})

test_that("group fixture generation uses native notices for the chosen platform", {
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  cases <- data.frame(os = c("android", "android", "ios", "ios"),
                      language = c("hr-HR", "ta-IN", "ur-PK", "de-DE"),
                      clock = c("ampm", "ampm", "ampm", "24h"),
                      omitted = c(TRUE, FALSE, TRUE, FALSE))
  set.seed(639L)
  for (i in seq_len(nrow(cases))) {
    x <- cases[i, ]
    txt <- create_chatlog(os = x$os, language = x$language, time_format = x$clock,
                          media_excluded = x$omitted, n_chatters = 3, n_messages = 300,
                          chat_type = "group", path = folder, chatname = x$language)
    parsed <- parse_chat(file.path(folder, paste0(x$language, ".txt")), language = x$language,
                         anonymize = FALSE)
    rules <- locale_profile_matches(whatsapp_language_table(), x$language)
    rules <- rules[endsWith(rules$Settings, x$os), ]
    expect_length(txt, 300L)
    expect_equal(nrow(parsed), 300L, info = x$language)
    expect_equal(sum(!is.na(parsed$Media)), 10L, info = x$language)
    expect_equal(sum(!is.na(parsed$Location)), 5L, info = x$language)
    expected <- nrow(profile_pairs(rules$ObservedGroupSystem)) + 5L
    expect_equal(sum(!is.na(parsed$SystemMessage)), expected, info = x$language)
    expect_true(all(!is.na(parsed$SystemMessage[1:3])))
    expect_length(unique(parsed$Sender[is.na(parsed$SystemMessage)]), 3L)
    expect_false(is.unsorted(parsed$DateTime))
  }
  expect_error(create_chatlog(chat_type = "group", n_chatters = 2, path = NA), "at least three")
})
