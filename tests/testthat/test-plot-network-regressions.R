test_that("network renders interactions with the available summary columns", {
  chat <- readRDS(test_path("../../inst/ParsedWhatsAppChat.rds"))
  expect_s3_class(plot_network(chat, exclude_sm = TRUE), "visNetwork")
})

test_that("network interactions follow message timestamps when input is out of order", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct(c("2024-01-01 12:03", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
    TokCount = c(1, 1, 1)
  )
  chat$TimeOrder <- order(chat$DateTime)
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL")) {
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  }
  edges <- plot_network(chat, return_data = TRUE)
  expect_setequal(edges$Interaction, c("Carol Bob", "Alice Carol"))
})

test_that("equal-weight network edges have finite visible widths", {
  chat <- data.frame(
    Sender = c("Alice", "Bob", "Carol"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
    TokCount = c(1, 1, 1)
  )
  chat$TimeOrder <- order(chat$DateTime)
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL")) {
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  }
  network <- plot_network(chat)
  expect_gt(nrow(network$x$edges), 0)
  expect_true(all(is.finite(network$x$edges$width)))
})

test_that("network includes participants who only receive replies", {
  chat <- data.frame(
    Sender = c("Alice", "Bob"),
    DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01"), tz = "UTC"),
    TokCount = c(1, 1),
    TimeOrder = 1:2
  )
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL")) {
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  }
  network <- plot_network(chat)
  expect_setequal(network$x$nodes$id, c("Alice", "Bob"))
  expect_equal(nrow(network$x$edges), 1)
})

test_that("network rejects an empty chat before graph construction", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), TimeOrder = numeric())
  expect_error(plot_network(chat), "No messages available")
})

test_that("network rejects chats without a reply interaction", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), TokCount = 1, TimeOrder = 1L)
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL")) chat[[column]] <- list(NA_character_)
  expect_error(plot_network(chat), "No interactions available")
})
