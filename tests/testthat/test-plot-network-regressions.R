test_that("network renders interactions with the available summary columns", {
  chat <- readRDS(system.file("ParsedWhatsAppChat.rds", package = "WhatsR"))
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

test_that("network reports the selected UTC period and edge units", {
  chat <- data.frame(Sender = c("Alice", "Bob", "Alice"),
                     DateTime = as.POSIXct(c("2024-01-01 12:00", "2024-01-01 12:01", "2024-01-01 12:02"), tz = "UTC"),
                     TokCount = c(2, 3, 4), TimeOrder = 1:3)
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL"))
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  network <- plot_network(chat, edgetype = "TokCount")
  expect_match(network$x$main$text, "Reply network")
  expect_match(network$x$submain$text, "2024-01-01 12:00 to 2024-01-01 12:02 UTC")
  expect_match(network$x$submain$text, "tokens sent")
  expect_setequal(network$x$edges$title, c("Tokens sent: 3", "Tokens sent: 4"))
})

test_that("network uses stable participant colours and readable labels in subsets", {
  chat <- data.frame(Sender = c("Alice Able", "Bob Baker", "Carol Clark", "Bob Baker", "Alice Able"),
                     DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + 60 * 0:4,
                     TokCount = rep(1, 5), TimeOrder = 1:5)
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL"))
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  full <- plot_network(chat)
  subset <- plot_network(chat, names = c("Bob Baker", "Carol Clark"))
  expect_setequal(full$x$nodes$label, c("Alice Able", "Bob Baker", "Carol Clark"))
  expect_setequal(subset$x$nodes$label, c("Bob Baker", "Carol Clark"))
  full_colours <- setNames(full$x$nodes$color, full$x$nodes$label)
  subset_colours <- setNames(subset$x$nodes$color, subset$x$nodes$label)
  expect_identical(subset_colours["Bob Baker"], full_colours["Bob Baker"])
  expect_identical(subset_colours["Carol Clark"], full_colours["Carol Clark"])
  expect_true(all(nzchar(full$x$nodes$color)))
})

test_that("network fits a report panel without a tall canvas", {
  chat <- data.frame(Sender = c("Alice", "Bob"),
                     DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + 0:1,
                     TokCount = 1:2, TimeOrder = 1:2)
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL"))
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  network <- plot_network(chat)
  expect_identical(network$height, "560px")
  expect_identical(network$width, "100%")
  expect_identical(network$x$options$nodes$shape, "dot")
})
