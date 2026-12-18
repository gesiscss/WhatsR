test_that("the explorer filters and searches the active privacy view", {
  skip_if_not_installed("shiny")
  path <- system.file("extdata", "examples", "englishandroid24h.txt", package = "WhatsR", mustWork = TRUE)
  combined <- parse_chat(path, anonymize = "add")
  raw <- parse_chat(path, anonymize = FALSE)
  anonymous <- parse_chat(path, anonymize = TRUE)
  expect_s3_class(explore_chat(combined, launch = FALSE), "shiny.appobj")
  expect_s3_class(explore_chat(raw, launch = FALSE), "shiny.appobj")
  expect_s3_class(explore_chat(anonymous, launch = FALSE), "shiny.appobj")
  expect_error(explore_chat(anonymous, view = "raw", launch = FALSE), "unavailable")

  first <- which(!is_chat_system_message(combined))[1L]
  raw_name <- as.character(combined$Sender[first])
  alias <- as.character(combined$Sender_anon[first])
  combined$Mentions[[first]] <- paste0("@", raw_name)
  combined$Mentions_anon[[first]] <- paste0("@", alias)
  private <- chat_explorer_view(combined, "anonymous")
  expect_false(any(c("Message", "Flat", "TokVec", "SystemMessage", "Sender_anon") %in% names(private)))
  expect_true(all(private$Sender %in% c(as.character(combined$Sender_anon), "WhatsApp System Message")))
  expect_true(all(is.na(private$Location) | private$Location == "Location shared"))
  expect_identical(private$Mentions[[first]], paste0("@", alias))

  shiny::testServer(chat_explorer_server(combined, "anonymous"), {
    session$setInputs(section = "dataset", page_size = "15", search = raw_name)
    expect_match(output$page_info, "0 messages")
    session$setInputs(search = "", senders = alias, hide_system = TRUE)
    expect_true(all(selected()$Sender == alias))
    expect_false(any(is_chat_system_message(selected())))

    session$setInputs(view = "raw", search = raw_name, columns = "All fields")
    expect_match(output$records, raw_name, fixed = TRUE)
    expect_match(output$records, "URL", fixed = TRUE)
    expect_identical(senders(), raw_name)
    session$setInputs(view = "anonymous")
    expect_identical(senders(), alias)
    expect_match(output$page_info, "0 messages")
    session$setInputs(search = "")
    expect_false(grepl(">Message</th>", output$records, fixed = TRUE))
  })
})

test_that("the explorer checks every potentially identifying column", {
  path <- system.file("extdata", "examples", "englishandroid24h.txt", package = "WhatsR")
  combined <- parse_chat(path, anonymize = "add")
  combined$Message <- NULL
  expect_identical(chat_explorer_views(combined), c("anonymous", "raw"))
  private <- chat_explorer_view(combined, "anonymous")
  expect_identical(private$Sender, as.character(combined$Sender_anon))
  combined$Sender_anon <- NULL
  expect_error(explore_chat(combined, view = "anonymous", launch = FALSE), "unavailable")
  expect_error(explore_chat(combined, launch = FALSE), "unavailable")

  anonymous <- parse_chat(path, anonymize = TRUE)[1, , drop = FALSE]
  anonymous$Location <- "live location shared"
  expect_identical(chat_explorer_views(anonymous), "anonymous")
  originals <- list(
    Sender = "Alice", Message = NA_character_, Flat = "private", TokVec = I(list("private")),
    SystemMessage = "Alice joined", URL = I(list("https://example.org/private")),
    Media = "Alice.jpg", Location = "51.5, 0.1", Mentions = I(list("@Alice"))
  )
  for (column in names(originals)) {
    mixed <- anonymous
    mixed[[column]] <- originals[[column]]
    expect_identical(chat_explorer_views(mixed), "raw", info = column)
    expect_error(chat_explorer_view(mixed, "anonymous"), "unavailable", info = column)
  }
})

test_that("the overview shows activity across quiet periods in long chats", {
  skip_if_not_installed("shiny")
  data <- data.frame(DateTime = as.POSIXct(c("2010-03-19", "2022-12-22"), tz = "UTC"),
                     TokCount = c(2L, 7L))
  days <- as.Date(c("2010-01-01", "2022-12-31"))
  history <- chat_explorer_history_data(data, days, "Messages")
  expect_identical(history$interval, "quarter")
  expect_length(history$counts, 52L)
  expect_equal(history$counts[c(1L, 52L)], c(1L, 1L))
  expect_true(all(history$counts[2:51] == 0))
  tokens <- chat_explorer_history_data(data, days, "Tokens")
  expect_equal(sum(tokens$counts), 9)
  expect_match(as.character(chat_explorer_history(data, days, "Tokens")), "Quarterly totals")
})

test_that("preview links set chart controls without changing the shared filters", {
  skip_if_not_installed("shiny")
  path <- system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR", mustWork = TRUE)
  d <- readRDS(path)
  alias <- as.character(d$Sender_anon[!is_chat_system_message(d)][1L])
  shiny::testServer(chat_explorer_server(d, "anonymous"), {
    session$setInputs(section = "overview", senders = alias, hide_system = TRUE)
    expect_match(output$previews$html, 'data-network-mode="timeline"', fixed = TRUE)
    expect_match(output$previews$html, 'data-network-mode="mention"', fixed = TRUE)
    expect_match(output$previews$html, 'data-plot="Locations"', fixed = TRUE)

    session$setInputs(history_measure = "Tokens")
    expect_match(output$history$html, 'data-plot="Tokens over time"', fixed = TRUE)
    session$setInputs(open_plot = list(chart = "Tokens over time", raw = FALSE, history = TRUE),
                      section = "plots")
    expect_identical(active()$preset$plot, "cumsum")
    expect_match(output$plot_image$src, "data:image/png", fixed = TRUE)
    expect_false(grepl("Chart filters", output$plot_controls$html, fixed = TRUE))

    session$setInputs(open_plot = list(chart = "Messages", raw = FALSE, history = TRUE))
    expect_identical(active()$preset$plot, "cumsum")
    expect_match(output$plot_image$src, "data:image/png", fixed = TRUE)

    session$setInputs(open_plot = list(chart = "Messages", raw = FALSE, history = FALSE))
    expect_identical(active()$preset$plot, "bar")
    expect_match(output$plot_controls$html, '<option value="bar" selected>', fixed = TRUE)
    expect_match(output$plot_image$src, "data:image/png", fixed = TRUE)

    session$setInputs(senders = character())
    session$setInputs(open_plot = list(chart = "Network", raw = FALSE, network_mode = "timeline"))
    expect_identical(active()$name, "Network")
    expect_identical(active()$preset$network_mode, "timeline")
    expect_match(output$plot_controls$html, '<option value="timeline" selected>', fixed = TRUE)
    expect_no_error(output$network)
    session$setInputs(open_plot = list(chart = "Network", raw = FALSE, network_mode = "mention"))
    expect_identical(active()$preset$network_mode, "mention")
    expect_match(output$plot_controls$html, '<option value="mention" selected>', fixed = TRUE)
  })
})

test_that("feature defaults limit crowded plots and respect chosen categories", {
  skip_if_not_installed("shiny")
  spec <- chat_explorer_plots()$Emoji
  data <- data.frame(Sender = paste0("Person_", seq_len(30L)))
  counts <- stats::setNames(c(20L, rep(5L, 19L), 1L), paste0("Emoji_", 1:21))
  read <- function(key, default) default
  auto <- chat_explorer_feature_settings("Emoji", spec, data, read, counts, TRUE)$args
  expect_identical(auto$min_occur, 5L)
  expect_length(auto$emoji_vec, 15L)
  expect_true(auto$emoji_size < 9)
  expect_false("font_family" %in% names(auto))

  read <- function(key, default) if (key == "categories") "Emoji_21" else default
  chosen <- chat_explorer_feature_settings("Emoji", spec, data, read, counts, TRUE)$args
  expect_identical(chosen$emoji_vec, "Emoji_21")
  expect_null(chosen$min_occur)
  expect_equal(chosen$emoji_size, 9)

  read <- function(key, default) if (key == "plot") "splitbar" else default
  comparison <- chat_explorer_feature_settings("Emoji", spec, data, read, counts, TRUE)$args
  expect_equal(comparison$top, 3)
  expect_null(comparison$min_occur)
  expect_true(comparison$emoji_size < auto$emoji_size)
})

test_that("category search keeps chosen values visible", {
  skip_if_not_installed("shiny")
  html <- as.character(chat_explorer_category_list(
    "categories", c(jpg = 7L, png = 5L, opus = 2L), "opus", "image-not-found"
  ))
  expect_match(html, 'type="checkbox"', fixed = TRUE)
  expect_match(html, 'value="opus" checked', fixed = TRUE)
  expect_false(grepl('value="jpg"', html, fixed = TRUE))
})
