test_that("network renders interactions with the available summary columns", {
  chat <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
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
  expect_setequal(network$x$nodes$label, c("Alice", "Bob"))
  expect_equal(anyDuplicated(network$x$nodes$id), 0L)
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

test_that("network uses a larger canvas and repulsive layout", {
  chat <- data.frame(Sender = c("Alice", "Bob"),
                     DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + 0:1,
                     TokCount = 1:2, TimeOrder = 1:2)
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL"))
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  network <- plot_network(chat)
  expect_identical(network$height, "800px")
  expect_identical(network$width, "100%")
  expect_identical(network$x$options$nodes$shape, "dot")
  expect_lt(network$x$options$physics$barnesHut$gravitationalConstant, -2000)
  expect_equal(network$x$options$physics$barnesHut$avoidOverlap, 1)
  expect_false(network$x$options$interaction$selectConnectedEdges)

  empty_metric <- plot_network(chat, edgetype = "EmojiCount")
  expect_equal(nrow(empty_metric$x$edges), 0)
  expect_equal(nrow(empty_metric$x$nodes), 2)
})

test_that("network click handler highlights nodes and edges and clears selection", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "Node.js is needed to execute the widget's click handler.")
  chat <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
  widget <- plot_network(chat, exclude_sm = TRUE)
  hook <- widget$jsHooks$render[[1L]]$code
  script <- tempfile(fileext = ".js")
  log <- tempfile()
  on.exit(unlink(c(script, log)))
  fixture <- readLines(test_path("fixtures", "widgets", "network-focus.js"))
  writeLines(c(paste0("const render = (", hook, ");"), fixture), script)

  status <- system2(node, shQuote(script), stdout = log, stderr = log)
  expect_equal(status, 0L, info = paste(readLines(log, warn = FALSE), collapse = "\n"))
})

test_that("plot_network preserves a caller's global counter", {
  had_counter <- exists("counter", envir = .GlobalEnv, inherits = FALSE)
  if (had_counter) old_counter <- get("counter", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_counter) {
      assign("counter", old_counter, envir = .GlobalEnv)
    } else {
      rm(list = "counter", envir = .GlobalEnv)
    }
  })
  assign("counter", "caller value", envir = .GlobalEnv)

  chat <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
  for (collapse in c(FALSE, TRUE)) {
    plot_network(chat, collapse_sessions = collapse, exclude_sm = TRUE)
    expect_identical(get("counter", envir = .GlobalEnv, inherits = FALSE), "caller value")
  }
})

test_that("network keeps replies between names containing spaces and underscores distinct", {
  chat <- data.frame(
    Sender = c("Alice Bob", "Alice_Bob", "Alice Bob", "Alice_Bob", "Alice__Bob"),
    DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 0:4,
    TokCount = 1:5, TimeOrder = 1:5
  )
  for (column in c("Smilies", "Emoji", "Location", "Media", "URL")) {
    chat[[column]] <- rep(list(NA_character_), nrow(chat))
  }

  for (collapse in c(FALSE, TRUE)) {
    network <- plot_network(chat, collapse_sessions = collapse)
    nodes <- network$x$nodes
    edges <- network$x$edges
    expect_setequal(nodes$label, unique(chat$Sender))
    expect_equal(anyDuplicated(nodes$id), 0L)
    expect_false(any(edges$from == edges$to))
    expect_setequal(
      paste(nodes$label[match(edges$from, nodes$id)], nodes$label[match(edges$to, nodes$id)], sep = " -> "),
      c("Alice_Bob -> Alice Bob", "Alice Bob -> Alice_Bob", "Alice__Bob -> Alice_Bob")
    )

    interactions <- plot_network(chat, return_data = TRUE, collapse_sessions = collapse)
    reply <- interactions$Sender == "Alice_Bob" & interactions$AnsweredTo == "Alice Bob"
    reverse_reply <- interactions$Sender == "Alice Bob" & interactions$AnsweredTo == "Alice_Bob"
    expect_equal(nrow(interactions), 3)
    expect_equal(interactions$n[reply], 2)
    expect_equal(interactions$n[reverse_reply], 1)
    expect_identical(interactions$Interaction[reply], interactions$Interaction[reverse_reply])
  }
})
