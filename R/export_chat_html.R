#' Export a parsed chat as a searchable HTML transcript
#'
#' @param data A data frame returned by \code{\link{parse_chat}}.
#' @param file Path to the output HTML file.
#' @param title Heading shown above the transcript.
#' @param outgoing Sender names shown in green on the right. By default, the
#'   first sender in chronological order is used. Use \code{character(0)}
#'   to place all participant messages on the left.
#' @param anonymize For combined parsed data, use anonymized senders and retained
#'   metadata. Message text is omitted. Data parsed with anonymize = TRUE is
#'   displayed using its available fields.
#' @param background Optional path to a PNG wallpaper to embed in the HTML file.
#' @param overwrite Allow an existing output file to be replaced.
#' @param show_time_range Show the first and last exported timestamps in UTC
#'   beneath the title. Default is TRUE.
#' @return The absolute path to the written HTML file, invisibly.
#' @details The HTML file works offline. Search matches message text, sender
#'   names, and timestamps. Messages with the same timestamp keep their input
#'   order. The file contains the displayed chat content and can be opened in
#'   any browser. Attachments are represented by the export text or retained
#'   metadata. The attachment files themselves are outside the transcript.
#' @examples
#' chat <- parse_chat(system.file("extdata", "examples", "englishandroid24h.txt", package = "WhatsR"))
#' export_chat_html(chat, tempfile(fileext = ".html"))
#' @export
export_chat_html <- function(data, file, title = "Chat transcript", outgoing = NULL,
                             anonymize = FALSE, background = NULL, overwrite = FALSE,
                             show_time_range = TRUE) {
  if (!is.data.frame(data) || !all(c("Sender", "DateTime") %in% names(data)) ||
      !inherits(data$DateTime, "POSIXt")) {
    stop("'data' must be a parsed chat with Sender and DateTime columns.", call. = FALSE)
  }
  checkmate::assert_string(file, min.chars = 1)
  checkmate::assert_string(title, min.chars = 1)
  checkmate::assert_character(outgoing, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_flag(anonymize)
  checkmate::assert_flag(overwrite)
  checkmate::assert_flag(show_time_range)
  file <- path.expand(file)
  if (!dir.exists(dirname(file))) stop("The output directory does not exist.", call. = FALSE)
  if (dir.exists(file)) stop("'file' must be an HTML file path.", call. = FALSE)
  if (!overwrite && file.exists(file)) stop("Output already exists. Use overwrite = TRUE to replace it.", call. = FALSE)

  escape <- function(x) {
    x <- enc2utf8(as.character(x))
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    gsub("'", "&#39;", x, fixed = TRUE)
  }

  data <- data[order(data$DateTime, seq_len(nrow(data)), na.last = TRUE), , drop = FALSE]
  system <- is_chat_system_message(data)
  private_view <- anonymize || !"Message" %in% names(data)
  sender <- as.character(data$Sender)
  message <- if (private_view) rep(NA_character_, nrow(data)) else as.character(data$Message)
  if (private_view && "Message" %in% names(data)) {
    sender_col <- intersect(c("Sender_anon", "Anonymous"), names(data))[1L]
    if (is.na(sender_col)) {
      stop("For anonymized HTML, parse the chat with anonymize = TRUE or 'add'.", call. = FALSE)
    }
    sender <- as.character(data[[sender_col]])
    # Only the anonymized columns introduced by parse_chat() may supply metadata here.
    media <- data$Media_anon
    urls <- data$URL_anon
    locations <- data$Location_anon
  } else {
    media <- data$Media
    urls <- if (private_view) data$URL else NULL
    locations <- data$Location
  }

  if (private_view) {
    # Combined exports can retain original information in WhatsApp System Messages.
    keep <- !system
    data <- data[keep, , drop = FALSE]
    sender <- sender[keep]
    message <- message[keep]
    media <- media[keep]
    urls <- urls[keep]
    locations <- locations[keep]
    system <- system[keep]
  }

  sender[is.na(sender) | !nzchar(sender)] <- "Unknown sender"
  participant <- unique(sender[!system])
  if (is.null(outgoing)) outgoing <- utils::head(participant, 1L)
  if (any(!outgoing %in% participant)) {
    stop("'outgoing' must name senders as displayed in the transcript.", call. = FALSE)
  }
  outgoing_row <- sender %in% outgoing & !system
  hues <- seq(15, 375, length.out = length(participant) + 1L)
  sender_colors <- grDevices::hcl(hues[seq_along(participant)], c = 42, l = 36)
  title_html <- escape(title)

  # Restore parse_chat()'s default line-break marker and keep message content as text.
  message <- gsub(" start_newline ", "\n", message, fixed = TRUE)
  missing_text <- which(is.na(message) | !nzchar(trimws(message)))
  for (i in missing_text) {
    emoji <- if (!is.null(data$Emoji)) unlist(data$Emoji[[i]])
    extensions <- if (!is.null(media)) unique(media_plot_extensions(unlist(media[[i]])))
    extensions <- extensions[!is.na(extensions)]
    details <- c(
      if (length(emoji)) paste(emoji[!is.na(emoji)], collapse = ""),
      if (length(extensions)) paste("Attachment", extensions, sep = " \u00b7 "),
      if (!is.null(urls)) anonymize_url_domains(unlist(urls[[i]])),
      if (!is.null(locations) && any(!is.na(locations[[i]]))) "Location shared"
    )
    details <- details[!is.na(details) & nzchar(details)]
    fallback <- if (!private_view && system[i] && !is.null(data$SystemMessage)) {
      as.character(data$SystemMessage[i])
    } else NA_character_
    if (is.na(fallback) || !nzchar(fallback)) {
      token_count <- data$TokCount[i]
      fallback <- if (isTRUE(is.finite(token_count))) {
        sprintf("[%s Tokens]", format(token_count, trim = TRUE, scientific = FALSE))
      } else "Message text unavailable"
    }
    message[i] <- if (length(details)) paste(details, collapse = "\n") else fallback
  }

  times <- as.POSIXct(data$DateTime)
  day <- format(times, "%Y-%m-%d", tz = "UTC")
  day[is.na(day)] <- ""
  day_text <- format(times, "%d %B %Y", tz = "UTC")
  day_text[is.na(day_text)] <- "Unknown date"
  timestamp <- format(times, "%H:%M", tz = "UTC")
  timestamp[is.na(timestamp)] <- ""
  iso <- format(times, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  iso[is.na(iso)] <- ""
  new_day <- !duplicated(day)
  date_row <- ifelse(new_day, paste0('<div class="day"><span>', escape(day_text), '</span></div>'), "")

  classes <- ifelse(system, "system", ifelse(outgoing_row, "outgoing", "incoming"))
  sender_html <- escape(sender)
  author <- ifelse(system, '<span class="author" data-search>WhatsApp System Message</span>',
    paste0('<span class="author" data-search style="--author:', sender_colors[match(sender, participant)],
           '">', sender_html, '</span>'))
  transcript <- if (nrow(data)) paste0(
    date_row, '<article class="entry ', classes, '"><div class="bubble">',
    author, '<p class="message" data-search>', escape(message), '</p>',
    '<time datetime="', iso, '" data-search>', timestamp, '</time></div></article>'
  ) else '<p class="empty">No messages to display.</p>'

  css <- readLines(system.file("chat-html", "transcript.css", package = "WhatsR"), warn = FALSE)
  js <- readLines(system.file("chat-html", "transcript.js", package = "WhatsR"), warn = FALSE)
  wallpaper <- if (!is.null(background)) {
    checkmate::assert_file_exists(background)
    expected <- as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))
    if (!identical(readBin(background, "raw", n = 8L), expected)) {
      stop("'background' must be a PNG file.", call. = FALSE)
    }
    encoded <- jsonlite::base64_enc(readBin(background, "raw", n = file.info(background)$size))
    paste0(".transcript{background-image:url(data:image/png;base64,",
           gsub("[\r\n]", "", encoded), ");background-size:min(100vw,43rem) auto}")
  }
  count <- function(n, singular, plural = paste0(singular, "s")) {
    paste(format(n, big.mark = ",", trim = TRUE), if (n == 1L) singular else plural)
  }
  metadata <- paste(count(nrow(data), "message"), count(length(participant), "participant"),
                    sep = " \u00b7 ")
  time_range <- ""
  if (show_time_range && any(!is.na(times))) {
    bounds <- format(range(times, na.rm = TRUE), "%Y-%m-%d %H:%M", tz = "UTC")
    time_range <- paste0('<p class="time-range">', paste(unique(bounds), collapse = " \u2013 "),
                         ' UTC</p>')
  }

  page <- c(
    '<!doctype html><html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    paste0('<meta http-equiv="Content-Security-Policy" content="default-src &apos;none&apos;; ',
           'img-src data:; style-src &apos;unsafe-inline&apos;; script-src &apos;unsafe-inline&apos;; ',
           'base-uri &apos;none&apos;; form-action &apos;none&apos;">'),
    paste0('<title>', title_html, '</title><style>'), css, wallpaper, '</style></head><body>',
    '<header class="masthead"><div class="masthead-inner">',
    paste0('<div class="heading"><h1>', title_html, '</h1><p>', metadata, '</p>', time_range, '</div>'),
    '<div class="search" role="search"><div class="search-field">',
    '<label class="visually-hidden" for="query">Search transcript</label>',
    '<input id="query" type="search" placeholder="Search transcript" autocomplete="off">',
    '<button id="previous" type="button" aria-label="Previous match" title="Previous match" disabled>&uarr;</button>',
    '<button id="next" type="button" aria-label="Next match" title="Next match" disabled>&darr;</button>',
    '</div><span id="status" aria-live="polite"></span></div></div></header>',
    '<main class="transcript" aria-label="Chat transcript"><div class="thread">',
    transcript, '</div></main><script>', js, '</script></body></html>'
  )
  temp_file <- tempfile(".whatsr-", tmpdir = dirname(file))
  on.exit(unlink(temp_file), add = TRUE)
  writeLines(enc2utf8(page), temp_file, useBytes = TRUE)
  if (!overwrite && file.exists(file)) stop("Output already exists. Use overwrite = TRUE to replace it.", call. = FALSE)
  if (!file.rename(temp_file, file)) stop("Could not save the HTML transcript.", call. = FALSE)
  invisible(normalizePath(file, mustWork = TRUE))
}
