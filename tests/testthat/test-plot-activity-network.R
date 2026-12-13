activity_network_chat <- function() {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Bob", "Bob", "Cara"),
    DateTime = as.POSIXct(c("2024-01-01 23:55:00", "2024-01-01 23:59:00",
                            "2024-01-02 00:00:00", "2024-01-02 00:00:00",
                            "2024-01-04 12:00:00"), tz = "UTC"),
    TokCount = c(10, 2, 3, 4, 5)
  )
  chat$Emoji <- list(NA, c("one", NA, "two"), "three", NA, NA)
  chat$TimeOrder <- seq_len(nrow(chat))
  chat
}

test_that("message playback creates directed feature edges and introduces nodes on time", {
  chat <- activity_network_chat()
  timeline <- plot_activity_network(chat, return_data = TRUE)
  expect_identical(timeline$nodes$label, c("Alice", "Bob", "Cara"))
  expect_identical(timeline$nodes$first, c(1L, 2L, 5L))
  expect_equal(timeline$steps$DateTime, chat$DateTime)
  expect_false(any(timeline$updates$Step == 1L))
  self <- with(timeline$edges, id[from == to & Feature == "TokCount"])
  expect_equal(timeline$updates$Total[timeline$updates$Edge == self], c(3, 7))
  emoji <- with(timeline$edges, id[from == 2L & to == 1L & Feature == "EmojiCount"])
  expect_equal(timeline$updates$Increase[timeline$updates$Edge == emoji], 2)
  expect_s3_class(plot_activity_network(chat), "htmlwidget")
})

test_that("collapsed sessions retain attribution and accumulate on the actual UTC day", {
  chat <- activity_network_chat()
  timeline <- plot_activity_network(chat, step = "day", collapse_sessions = TRUE,
                                    return_data = TRUE)
  expect_false(any(timeline$edges$from == timeline$edges$to))
  expect_identical(timeline$nodes$first, c(1L, 1L, 4L))
  expect_equal(nrow(timeline$steps), 4L)
  expect_false(any(timeline$updates$Step == 3L))
  tok <- with(timeline$edges, id[from == 2L & to == 1L & Feature == "TokCount"])
  token_updates <- timeline$updates[timeline$updates$Edge == tok, ]
  expect_equal(token_updates$Step, c(1, 2))
  expect_equal(token_updates$Increase, c(2, 7))
  expect_equal(token_updates$Total, c(2, 9))
  expect_setequal(timeline$edges$Feature, c("TokCount", "EmojiCount"))
  expect_equal(unique(timeline$edges$maximum), 9)
  expect_error(plot_activity_network(chat, edgetype = "n"), "supported edge types")

  static <- plot_network(chat, collapse_sessions = TRUE, return_data = TRUE)
  expect_equal(static$TokCount[static$Sender == "Bob"], 9)
  expect_equal(static$n[static$Sender == "Bob"], 1)
})

test_that("selection happens before attribution and supports a one-sender timeline", {
  chat <- activity_network_chat()
  sliced <- plot_activity_network(chat, names = "Bob", collapse_sessions = TRUE,
                                   edgetype = "TokCount", return_data = TRUE)
  expect_equal(nrow(sliced$steps), 3)
  expect_equal(nrow(sliced$nodes), 1)
  expect_equal(nrow(sliced$updates), 0)

  chat$Sender[3] <- "WhatsApp System Message"
  timeline <- plot_activity_network(chat, exclude_sm = TRUE, return_data = TRUE)
  expect_false("WhatsApp System Message" %in% timeline$nodes$label)
  expect_equal(nrow(timeline$steps), 4)
})
