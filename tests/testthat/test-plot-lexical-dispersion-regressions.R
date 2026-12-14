test_that("lexical dispersion rejects an empty chat", {
  chat <- data.frame(Sender = character(), DateTime = as.POSIXct(character(), tz = "UTC"), Flat = character())
  expect_error(plot_lexical_dispersion(chat), "No messages available")
})

test_that("lexical dispersion rejects filters with no messages", {
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct("2024-01-01", tz = "UTC"), Flat = "hello")
  expect_error(plot_lexical_dispersion(chat, names = "Bob"), "No messages available")
})

test_that("dispersion matches phrases within messages and preserves word positions", {
  chat <- data.frame(Sender = c("Alice", "Bob", "Alice"),
                     DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 1:3,
                     Flat = c("unhappy New York again", "new", "york Happy"))
  p <- plot_lexical_dispersion(chat, keywords = c("HAPPY", "new~~york"),
                               total.color = NULL, wrap = "", plot = FALSE)
  expect_equal(as.character(p$data$word), c("happy", "happy", "new york"))
  expect_equal(p$data$word.num, c(1, 7, 2))
  expect_equal(p$data$orig.row.num, c(1, 3, 1))
  expect_true(all(p$data$summary == "sub"))
})

test_that("dispersion keeps style settings and positions restart in separate columns", {
  chat <- data.frame(Sender = c("Alice", "Bob"),
                     DateTime = as.POSIXct("2024-01-01", tz = "UTC") + 1:2,
                     Flat = c("hello again", "hello again"))
  p <- plot_lexical_dispersion(chat, keywords = "hello", plot = FALSE,
                               rm.vars = c("First", "Second"), symbol = 16, size = 2,
                               color = "red", rev.factor = FALSE)
  expect_equal(p$data$word.num, rep(1, 4))
  expect_equal(p$data$time, rep(c("First", "Second"), 2))
  expect_equal(levels(p$data$grouping), c("all", "Alice", "Bob"))
  expect_equal(p$layers[[1]]$aes_params$shape, 16)
  expect_equal(p$layers[[1]]$aes_params$size, 2)
})
