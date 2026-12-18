# Native records from the December 2026 group exports, with names replaced.
test_that("native Android and iPhone mentions map to the corresponding senders", {
  for (os in c("android", "ios")) {
    path <- test_path("fixtures", "chats", paste0("mentions-", os, ".txt"))
    raw <- parse_chat(path, anonymize = FALSE, date_order = "mdy")
    both <- parse_chat(path, anonymize = "add", date_order = "mdy")
    private <- parse_chat(path, anonymize = TRUE, date_order = "mdy")
    expect_identical(raw$Message, both$Message)
    expect_identical(raw$Mentions, both$Mentions)
    expect_identical(both$Mentions_anon, private$Mentions)
    expect_true(all(lengths(raw$Mentions[c(1L, 3L, 5L)]) == 0L))
    third <- if (os == "ios") "~\u202fJules" else "Jules"
    expect_identical(raw$Mentions[[2L]], c("@Alex", paste0("@", third)))
    expect_identical(raw$Mentions[[4L]], "@Mara")
    expect_identical(raw$Mentions[[6L]], c("@Mara", "@Alex"))
    expect_identical(raw$Mentions[[7L]], paste0("@", third))
    expect_false(any(c("Message", "Mentions_anon") %in% names(private)))

    for (i in seq_len(nrow(raw))) {
      targets <- match(sub("^@", "", raw$Mentions[[i]]), raw$Sender)
      expected <- paste0("@", as.character(both$Sender_anon[targets]), recycle0 = TRUE)
      expect_identical(both$Mentions_anon[[i]], expected)
    }
  }
})

test_that("unresolved names are retained only in the raw mention column", {
  path <- test_path("fixtures", "chats", "mentions-android.txt")
  lines <- readLines(path, encoding = "UTF-8")
  excerpt <- tempfile(fileext = ".txt")
  on.exit(unlink(excerpt))
  writeLines(lines[!grepl("Jules: ", lines, fixed = TRUE)], excerpt, useBytes = TRUE)
  chat <- parse_chat(excerpt, anonymize = "add", date_order = "mdy")
  expect_identical(chat$Mentions[[2L]], c("@Alex", "@Jules"))
  alex <- as.character(chat$Sender_anon[match("Alex", chat$Sender)])
  expect_identical(chat$Mentions_anon[[2L]], paste0("@", alex))
})

test_that("mention networks count repeated tags and respect endpoint and time filters", {
  path <- test_path("fixtures", "chats", "mentions-android.txt")
  chat <- parse_chat(path, anonymize = TRUE, date_order = "mdy", tz = "UTC")
  chat <- rbind(chat, chat[2L, ])
  mara <- as.character(chat$Sender[2L])
  alex <- as.character(chat$Sender[4L])
  full <- plot_network(chat, network_type = "mention", return_data = TRUE)
  expect_named(full, c("Sender", "Mentioned", "n"))
  expect_equal(sum(full$n), 8L)
  expect_equal(full$n[full$Sender == mara & full$Mentioned == alex], 2L)
  selected <- plot_network(chat, network_type = "mention", names = c(mara, alex),
                           starttime = "2026-12-10 12:50", endtime = "2026-12-10 13:00",
                           return_data = TRUE)
  expect_identical(selected, data.frame(Sender = mara, Mentioned = alex, n = 2L))
  widget <- plot_network(chat, network_type = "mention")
  expect_match(widget$x$main$text, "Mention network")
  expect_true(all(widget$x$edges$arrows == "to"))
  expect_true("Mentions: 2" %in% widget$x$edges$title)
  expect_error(plot_network(chat[1L, ], network_type = "mention"), "No resolved mentions")
  chat$Mentions <- NULL
  expect_error(plot_network(chat, network_type = "mention"), "Reparse")
})
