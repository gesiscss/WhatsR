test_that("tailoring filters system notices and preserves the original row values", {
  data <- data.frame(
    Sender = c("Alice", "WhatsApp System Message", "Alice", "Bob", "Alice"),
    DateTime = as.POSIXct("2024-06-01", tz = "UTC") + c(3, 2, 1, 4, NA),
    TimeOrder = c(3L, 2L, 1L, 4L, 5L), DisplayOrder = 1:5
  )
  attr(data, "detectedOS") <- "ios"
  result <- tailor_chat(data, names = c("Alice", "WhatsApp System Message"), exclude_sm = TRUE)
  expect_identical(result, data[c(1, 3), , drop = FALSE])
  expect_identical(result$TimeOrder, c(3L, 1L))
  expect_identical(attr(result, "detectedOS"), "ios")
  expect_equal(nrow(tailor_chat(data[FALSE, ])), 0)
})

test_that("chat summaries count people and notices independently of anonymization", {
  data <- data.frame(
    Sender = c("Person_1", "WhatsApp System Message", "Person_2"),
    DateTime = as.POSIXct("2024-06-01", tz = "UTC") + c(0, 30, NA),
    TokCount = c(3, NA, 2)
  )
  result <- summarize_chat(data)
  expect_equal(result$NumberOfParticipants, 2)
  expect_equal(result$NumberOfSystemMessages, 1)
  expect_equal(result$StartDate, data$DateTime[1])
  expect_equal(result$EndDate, data$DateTime[2])
  expect_equal(as.numeric(result$TimeSpan, units = "secs"), 30)
  expect_no_warning(empty <- summarize_chat(data[2, ], exclude_sm = TRUE))
  expect_equal(empty$NumberOfMessages, 0)
  expect_equal(empty$NumberOfParticipants, 0)
  expect_equal(empty$NumberOfSystemMessages, 0)
  expect_true(all(is.na(c(empty$StartDate, empty$EndDate))))
  expect_true(is.na(empty$TimeSpan))
})

test_that("token summaries report selected times per sender and omit empty selections", {
  data <- data.frame(
    Sender = c("Alice", "Bob", "Alice", "WhatsApp System Message", "Alice"),
    DateTime = as.POSIXct("2024-06-01", tz = "UTC") + c(60, 120, 180, 240, NA),
    TokCount = c(2, 4, 8, NA, 99)
  )
  result <- summarize_tokens_per_person(data, names = c("Bob", "WhatsApp System Message", "Alice"),
                                        exclude_sm = TRUE)
  expect_identical(names(result), c("Bob", "Alice"))
  expect_equal(result$Alice$Timespan, list(Start = data$DateTime[1], End = data$DateTime[3]))
  expect_equal(result$Bob$Timespan, list(Start = data$DateTime[2], End = data$DateTime[2]))
  expect_equal(unname(result$Alice$TokenStats["Mean"]), 5)
  expect_length(summarize_tokens_per_person(data, starttime = "2024-06-02"), 0)
})

test_that("chat and token summaries print compactly while retaining their list entries", {
  data <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct("2024-06-01", tz = "UTC") + c(0, 60),
    TokCount = c(1200, NA_real_)
  )
  chat <- summarize_chat(data)
  tokens <- summarize_tokens_per_person(data)
  expect_output(print(chat), "Tokens +1,200")
  expect_output(print(chat), "Period \\(UTC\\)")
  expect_output(print(tokens), "Sender +Min +Q1 +Median +Mean +Q3 +Max +Missing")
  expect_output(print(tokens), "Alice +2024-06-01 00:00:00")
  expect_output(print(summarize_tokens_per_person(data[FALSE, ])), "No messages in the selection")
  expect_identical(chat$NumberOfTokens, 1200)
  expect_identical(tokens$Alice$TokenStats[["Median"]], 1200)
})

test_that("token summaries retain their print method when subset", {
  chat <- data.frame(Sender = c("Alice", "Bob"), TokCount = c(2, 3),
                     DateTime = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC"))
  summary <- summarize_tokens_per_person(chat)
  expect_identical(summary[1], summary["Alice"])
  expect_output(print(summary[1]), "Tokens per message by sender")
  expect_output(print(summary["Alice"]), "Alice")
  expect_output(print(summary["Missing"]), "No matching senders")
  expect_identical(summary[["Alice"]]$TokenStats, base::summary(2))
})

test_that("partial donations report missing columns without guessing values", {
  data <- data.frame(Sender = "Person_1", TokCount = 3)
  attr(data, "tz") <- "Europe/Berlin"
  stats <- summarize_chat(data)
  expect_equal(stats$NumberOfTokens, 3)
  expect_true(is.na(stats$StartDate))
  expect_false(any(grepl("Period", capture.output(print(stats)))))
  expect_error(plot_messages(data), "Missing required columns: DateTime")
  expect_error(explore_chat(data, launch = FALSE), "DateTime, Emoji, Smilies, URL, Media, Location")
  data$DateTime <- as.POSIXct("2026-03-05", tz = "Europe/Berlin")
  expect_equal(sum(plot_messages(data, return_data = TRUE)$Freq), 1)
  expect_error(plot_links(data), "Missing required columns: URL")
  expect_error(plot_emoji(data), "Missing required columns: Emoji, EmojiDescriptions")
  expect_error(plot_network(data, mode = "timeline", edgetype = "MediaCount"), "Missing required columns: Media")
  names(data)[1] <- "Sender_anon"
  expect_error(plot_messages(data), "Missing required columns: Sender")
})

test_that("filters require a complete local date with optional hours and minutes", {
  bounds <- function(start, end = "2026-04-01") chat_bounds(start, end, "Europe/Berlin")
  expect_identical(bounds("2024-02-29"), bounds("2024-02-29 00:00"))
  expect_equal(format(bounds("2026-03-05 15:45")[1L], "%H:%M:%S"), "15:45:00")
  for (bad in c("2026-02-29", "2026-03-05 28:05", "2026-03-05 15:60",
                "2026-03-05 15:45:00", "2026-03-05 15:45 typo", "2026-3-5", NA_character_)) {
    expect_error(bounds(bad), "starttime.*YYYY-MM-DD HH:MM")
    expect_error(bounds("2026-01-01", bad), "endtime.*YYYY-MM-DD HH:MM")
  }
})

test_that("filters reject skipped times and select the later repeated hour", {
  chat <- data.frame(Sender = "Alice", TokCount = 1:2,
                     DateTime = as.POSIXct("2026-10-25 00:15", tz = "UTC") + c(0, 3600))
  attr(chat, "tz") <- "Europe/Berlin"
  expect_error(tailor_chat(chat, starttime = "2026-03-29 02:15"), "starttime.*Europe/Berlin")
  expect_error(plot_messages(chat, endtime = "2026-03-29 02:15"), "endtime.*Europe/Berlin")
  expect_error(summarize_tokens_per_person(chat, starttime = "2026-03-29 02:15"), "starttime")
  expect_equal(nrow(tailor_chat(chat, starttime = "2026-03-29 02:15", tz = "UTC")), 2L)
  expect_identical(tailor_chat(chat, starttime = "2026-10-25 02:15")$TokCount, 2L)
})

test_that("summary and filter bounds use the chat zone unless overridden", {
  chat <- data.frame(Sender = c("Alice", "Bob"), TokCount = 1:2,
                     DateTime = as.POSIXct("2026-07-05 22:30:00", tz = "UTC") + c(0, 60))
  attr(chat, "tz") <- "Europe/Berlin"
  expect_output(print(summarize_chat(chat)), "Europe/Berlin")
  expect_output(print(summarize_chat(chat)), "2026-07-06 00:30:00")
  expect_output(print(summarize_chat(chat, tz = "UTC")), "2026-07-05 22:30:00")
  expect_equal(nrow(tailor_chat(chat, starttime = "2026-07-06 00:00")), 2L)
  expect_equal(nrow(tailor_chat(chat, starttime = "2026-07-06 00:00", tz = "UTC")), 0L)
  expect_length(summarize_tokens_per_person(chat, starttime = "2026-07-06"), 2L)
  expect_length(summarize_tokens_per_person(chat, starttime = "2026-07-06", tz = "UTC"), 0L)
  expect_output(print(summarize_tokens_per_person(chat, tz = "Asia/Kolkata")), "2026-07-06 04:00:00")
})
