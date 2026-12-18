#' @title Lexical dispersion plots for keywords in 'WhatsApp' chat logs
#' @description Visualizes the occurrence of specific keywords within the chat. Requires the raw message content to be contained in the preprocessed data
#' @param data A 'WhatsApp' chatlog that was parsed with \code{\link[WhatsR]{parse_chat}} using anonymize = FALSE or anonymize = "add".
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   WhatsR calculates the results as if excluded senders had never participated.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param keywords A vector of keywords to be displayed, default is c("hello","world").
#' @param return_data Default is FALSE, returns data frame used for plotting when TRUE.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param x_axis Use "position" (default) for word position or "time" for the
#'   timestamp of each matching message. Hits in the same message share a timestamp.
#' @param ... Optional plot settings: \code{title}, \code{xlab}, \code{ylab},
#'   \code{color}, \code{total.color} (use NULL to hide the combined row),
#'   \code{symbol}, \code{size}, \code{wrap}, \code{rev.factor}, \code{scales},
#'   \code{space}, \code{bg.color}, \code{horiz.color}, and \code{plot} (FALSE
#'   suppresses printing). \code{rm.vars} can supply one group per selected
#'   message for separate columns. \code{apostrophe.remove}, \code{digit.remove},
#'   and \code{char.keep} control text normalization; \code{char2space}
#'   designates the marker for spaces within a keyword.
#' @details Single-word keywords are matched case-insensitively as literal
#'   substrings of words. Phrases match adjacent words within the same message.
#' @import ggplot2
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
#' @export
#' @return Lexical Dispersion plots for specified keywords
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_lexical_dispersion(data, keywords = c("notebook", "library"))

plot_lexical_dispersion <- function(data,
                                    names = "all",
                                    starttime = "1960-01-01 00:00",
                                    endtime = "2200-01-01 00:00",
                                    keywords = c("hello", "world"),
                                    return_data = FALSE,
                                    exclude_sm = FALSE,
                                    ...,
                                    x_axis = c("position", "time"),
                                    tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)
  word.num <- grouping <- summary <- MessageTime <- NULL

  x_axis <- match.arg(x_axis)
  checkmate::assert_flag(return_data)
  checkmate::assert_character(keywords, any.missing = FALSE, min.len = 1L)

  require_chat_columns(data, c("DateTime", "Sender", "Flat"))
  bounds <- chat_bounds(starttime, endtime, tz)
  selected <- filter_chat_rows(data, "all", bounds, exclude_sm)
  if (!identical(names, "all")) selected <- selected[selected$Sender %in% names, , drop = FALSE]
  if (!nrow(selected)) stop("No messages available for lexical dispersion plotting after filtering.", call. = FALSE)
  if (!is.character(selected$Flat)) {
    stop("'data' must have a character Flat column from a parse that retains message text.",
         call. = FALSE)
  }

  options <- dispersion_options(...)
  keywords <- unique(trimws(tolower(keywords)))
  if (any(!nzchar(keywords))) stop("'keywords' must contain non-empty search terms.", call. = FALSE)
  hits <- dispersion_hits(selected, keywords, options)
  if (!nrow(hits)) stop("Keyword is not contained in the chat, try another keyword.", call. = FALSE)

  period <- range(data$DateTime, na.rm = TRUE)
  period[1L] <- max(period[1L], bounds[1L])
  period[2L] <- min(period[2L], bounds[2L])
  subtitle <- chat_period_label(period[1L], period[2L], tz)
  by_time <- x_axis == "time"
  title <- if (by_time) "Keywords over time" else "Keyword positions in the conversation"
  x_label <- if (by_time) paste0("Message timestamp (", tz, ")") else "Position in conversation (words)"

  out <- ggplot(hits, aes(x = word.num, y = grouping, colour = summary)) +
    geom_point(shape = options$symbol, size = options$size) +
    scale_colour_manual(values = c(sub = options$color, all = options$total.color), guide = "none") +
    theme_minimal(base_size = 12) +
    labs(title = if (is.null(options$title)) title else options$title,
         subtitle = subtitle,
         x = if (is.null(options$xlab)) x_label else options$xlab,
         y = if (is.null(options$ylab)) "Sender" else options$ylab) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          strip.text = element_text(face = "bold"),
          strip.text.y.right = element_text(angle = 0),
          strip.background = element_rect(fill = "grey95", colour = NA),
          panel.grid.minor = element_blank())
  if (is.null(options$rm.vars)) {
    out <- out + facet_grid(word ~ ., scales = options$scales, space = options$space)
  } else {
    out <- out + facet_grid(word ~ time, scales = options$scales, space = options$space)
  }
  if (!is.null(options$bg.color)) {
    out <- out + theme(panel.background = element_rect(fill = options$bg.color, colour = NA))
  }
  if (!is.null(options$horiz.color)) {
    out <- out + theme(panel.grid.major.y = element_line(colour = options$horiz.color))
  }
  if (by_time) {
    out <- out + aes(x = MessageTime) +
      scale_x_datetime(timezone = tz, limits = range(selected$DateTime))
  }

  if (isTRUE(options$plot)) print(out)
  if (return_data) selected else out
}

# Keep the order of the historical optional arguments for positional callers.
dispersion_options <- function(rm.vars = NULL, color = "blue", bg.color = NULL,
                               horiz.color = NULL, total.color = "black", symbol = "|",
                               title = NULL, rev.factor = TRUE, wrap = "'", xlab = NULL,
                               ylab = NULL, size = 4, plot = TRUE, char2space = "~~",
                               apostrophe.remove = FALSE, scales = "free", space = "free",
                               char.keep = char2space, digit.remove = TRUE, lower.case = TRUE) {
  as.list(environment(), all.names = TRUE)
}

dispersion_hits <- function(data, keywords, options) {
  text <- stringi::stri_trans_tolower(data$Flat)
  text[is.na(text)] <- ""
  text <- gsub("\\\\[rnt]", " ", text)
  if (isTRUE(options$digit.remove)) text <- gsub("[0-9]", " ", text)
  # Strip punctuation without splitting hyphenated words. Keep apostrophes
  # unless explicitly removed, and keep caller-supplied literal characters.
  punctuation <- stringi::stri_extract_all_regex(text, "[\\p{P}\\p{S}]")
  punctuation <- unique(unlist(punctuation, use.names = FALSE))
  keep <- unlist(strsplit(as.character(options$char.keep), "", fixed = TRUE), use.names = FALSE)
  if (!isTRUE(options$apostrophe.remove)) keep <- c(keep, "'", "\u2019")
  punctuation <- setdiff(punctuation[!is.na(punctuation)], keep)
  if (length(punctuation)) {
    text <- stringi::stri_replace_all_fixed(text, punctuation, "", vectorize_all = FALSE)
  }

  tokens <- strsplit(trimws(text), "[[:space:]]+")
  words <- as.character(unlist(tokens, use.names = FALSE))
  rows <- rep(seq_len(nrow(data)), lengths(tokens))
  times <- options$rm.vars
  if (is.list(times)) times <- do.call(paste, times)
  if (is.null(times)) times <- rep("time1", nrow(data))
  if (length(times) != nrow(data)) {
    stop("'rm.vars' must have one value per selected message.", call. = FALSE)
  }
  position <- if (length(rows)) stats::ave(seq_along(rows), times[rows], FUN = seq_along) else integer()

  hit_rows <- lapply(seq_along(keywords), function(i) {
    keyword <- keywords[i]
    if (nzchar(options$char2space)) keyword <- gsub(options$char2space, " ", keyword, fixed = TRUE)
    pieces <- strsplit(trimws(keyword), "[[:space:]]+")[[1L]]
    if (length(pieces) == 1L) {
      matches <- which(stringi::stri_detect_fixed(words, pieces))
    } else if (length(pieces) > 1L) {
      matches <- which(words == pieces[1L])
      matches <- matches[matches + length(pieces) - 1L <= length(words)]
      for (j in seq_along(pieces)[-1L]) {
        next_word <- matches + j - 1L
        matches <- matches[rows[matches] == rows[next_word] & words[next_word] == pieces[j]]
      }
    } else {
      matches <- integer()
    }
    data.frame(orig.row.num = rows[matches], word.num = position[matches],
               word = rep.int(i, length(matches)))
  })
  hits <- do.call(rbind, hit_rows)
  hits$MessageTime <- data$DateTime[hits$orig.row.num]
  hits$time <- times[hits$orig.row.num]
  hits$grouping <- as.character(data$Sender[hits$orig.row.num])
  hits$summary <- rep.int("sub", nrow(hits))

  sender_levels <- sort(unique(as.character(data$Sender)))
  if (isTRUE(options$rev.factor)) sender_levels <- rev(sender_levels)
  if (nrow(hits) && !is.null(options$total.color)) {
    combined <- hits
    combined$grouping <- if ("all" %in% sender_levels) "All senders" else "all"
    combined$summary <- "all"
    sender_levels <- c(combined$grouping[1L], sender_levels)
    hits <- rbind(hits, combined)
  }
  hits$grouping <- factor(hits$grouping, levels = unique(sender_levels))
  labels <- keywords
  if (nzchar(options$char2space)) labels <- gsub(options$char2space, " ", labels, fixed = TRUE)
  hits$word <- factor(hits$word, levels = seq_along(labels),
                      labels = paste0(options$wrap, labels, options$wrap))
  hits
}
