chat_explorer_history_data <- function(data, days, measure) {
  span <- as.numeric(diff(days))
  interval <- if (span < 42) "day" else if (span < 280) "week" else
    if (span < 2192) "month" else if (span < 9125) "quarter" else "year"
  ends <- as.Date(cut(days, interval))
  breaks <- seq(ends[1L], ends[2L], by = interval)
  boundaries <- c(breaks, seq(ends[2L], by = interval, length.out = 2L)[2L])
  date <- as.Date(data$DateTime, tz = chat_time_zone(data))
  bins <- findInterval(date, boundaries)
  values <- if (measure == "Tokens") data$TokCount else rep(1L, nrow(data))
  keep <- !is.na(bins) & bins > 0L & bins <= length(breaks)
  counts <- numeric(length(breaks))
  if (any(keep)) {
    totals <- rowsum(values[keep], bins[keep], na.rm = TRUE)
    counts[as.integer(rownames(totals))] <- totals[, 1L]
  }
  list(start = breaks, end = boundaries[-1L] - 1L, counts = counts, interval = interval)
}

chat_explorer_history <- function(data, days, measure) {
  t <- shiny::tags
  if (!nrow(data)) return(t$p(class = "empty-state", "No messages match these filters."))
  history <- chat_explorer_history_data(data, days, measure)
  ticks <- unique(round(pretty(c(0, max(1, history$counts)), n = 4)))
  ticks <- ticks[ticks >= 0]
  peak <- max(1, ticks, history$counts)
  dates <- unique(round(seq(1, length(history$start), length.out = 5)))
  date_format <- switch(history$interval, day = "%d %b", week = "%d %b", month = "%b %Y",
                        quarter = "%b %Y", year = "%Y")
  interval <- switch(history$interval, day = "Daily", week = "Weekly", month = "Monthly",
                     quarter = "Quarterly", year = "Yearly")
  tz <- chat_time_zone(data)
  active_days <- length(unique(as.Date(data$DateTime, tz = tz)))
  shiny::tagList(
    t$div(class = "history-summary",
      t$strong(chat_explorer_number(sum(history$counts))),
      t$span(tolower(measure)),
      t$span(class = "history-period", sprintf("%s totals \u00b7 %s active %s",
        interval, chat_explorer_number(active_days), if (active_days == 1L) "day" else "days"))),
    t$div(class = "history-chart",
      t$div(class = "history-y", `aria-hidden` = "true", lapply(ticks, function(value) {
        t$span(style = sprintf("bottom:%.3f%%", 100 * value / peak), chat_explorer_number(value))
      })),
      t$div(class = "history-body",
        t$div(class = "history-grid", `aria-hidden` = "true", lapply(ticks, function(value) {
          t$span(style = sprintf("bottom:%.3f%%", 100 * value / peak))
        })),
        t$div(class = "history-bars", role = "group",
          `aria-label` = paste(interval, measure, "in", tz), lapply(seq_along(history$counts), function(i) {
            start <- max(days[1L], history$start[i])
            end <- min(days[2L], history$end[i])
            date_label <- if (start == end) format(start, "%d %b %Y") else
              paste(format(c(start, end), "%d %b %Y"), collapse = " \u2013 ")
            label <- paste0(date_label, " \u00b7 ", chat_explorer_number(history$counts[i]), " ", tolower(measure))
            t$div(class = "history-column", tabindex = if (i == 1L) "0" else "-1",
              `aria-label` = label, `data-tip` = label,
              t$span(style = sprintf("height:%.3f%%", 100 * history$counts[i] / peak)))
          })))),
    t$div(class = "history-x", `aria-hidden` = "true", lapply(dates, function(i) {
      position <- if (length(history$start) == 1L) 50 else 100 * (i - 1) / (length(history$start) - 1)
      t$span(style = sprintf("left:%.3f%%", position), format(history$start[i], date_format))
    })))
}

chat_explorer_chart_link <- function(chart, raw = FALSE, history = FALSE, enabled = TRUE,
                                     network_mode = NULL, title = chart) {
  label <- if (raw) "Explore in Raw" else "Explore chart"
  shiny::tags$button(type = "button", class = "chart-link", disabled = if (!enabled) NA,
    `data-plot` = chart, `data-raw` = if (raw) "true",
    `data-history` = if (history) "true", `data-network-mode` = network_mode,
    `aria-label` = paste(label, title),
    label, shiny::icon("arrow-right"))
}

chat_explorer_participants <- function(data) {
  t <- shiny::tags
  people <- data[!is_chat_system_message(data) & !is.na(data$Sender), , drop = FALSE]
  if (!nrow(people)) return(t$p(class = "empty-state", "No participant activity for these filters."))
  groups <- split(people$TokCount, people$Sender, drop = TRUE)
  messages <- lengths(groups)
  ranked <- order(-messages, names(groups))
  shiny::tagList(t$p(class = "people-summary",
    sprintf("%d %s \u00b7 %s messages", length(groups), if (length(groups) == 1) "sender" else "senders",
            chat_explorer_number(nrow(people)))),
    t$div(class = "people-list", lapply(ranked, function(i) {
      sender <- names(groups)[i]
      share <- 100 * messages[i] / nrow(people)
      t$button(type = "button", class = "person", `data-sender` = sender,
        `aria-label` = paste("Filter to", sender),
        t$span(class = "person-line", t$strong(sender), t$b(chat_explorer_number(messages[i]))),
        t$span(class = "track", t$span(style = sprintf("width:%.3f%%", share))),
        t$span(class = "person-line small", t$span(sprintf("%.1f%% of messages", share)),
               t$span(paste(chat_explorer_number(sum(groups[[i]], na.rm = TRUE)), "tokens"))))
    })))
}

chat_explorer_preview_words <- function(data) {
  source <- data$TimeOrder
  if (length(source) > 2500L) source <- source[unique(round(seq(1, length(source), length.out = 2500L)))]
  words <- as.character(unlist(data$TokVec[source], use.names = FALSE))
  words <- tolower(words[!is.na(words) & words != "NA" & nzchar(words)])
  list(counts = sort(table(words), decreasing = TRUE), rows = source)
}

chat_explorer_preview_bars <- function(counts, unit = NULL) {
  t <- shiny::tags
  counts <- utils::head(sort(counts[!is.na(counts) & counts > 0], decreasing = TRUE), 3L)
  if (!length(counts)) return(NULL)
  t$div(class = "mini-bars", lapply(seq_along(counts), function(i) {
    label <- names(counts)[i]
    value <- chat_explorer_number(counts[i])
    t$div(title = paste(label, "\u00b7", value, unit),
      t$span(class = "mini-label", label), t$b(value),
      t$span(class = "mini-track", t$span(style = sprintf("width:%.3f%%", 100 * counts[i] / max(counts)))))
  }))
}

chat_explorer_preview_timeline <- function(counts, cumulative = FALSE) {
  t <- shiny::tags
  if (!length(counts) || !any(counts > 0, na.rm = TRUE)) return(NULL)
  # Summarize neighboring periods into at most 28 bars for the cards.
  positions <- pmin(28L, ceiling(seq_along(counts) * 28 / length(counts)))
  values <- as.numeric(tapply(counts, positions, if (cumulative) max else sum))
  t$div(class = "mini-timeline", `aria-hidden` = "true", lapply(values, function(count) {
    t$span(style = sprintf("height:%.3f%%", count / max(values) * 100))
  }))
}

chat_explorer_preview_distribution <- function(values, label, logarithmic = FALSE) {
  t <- shiny::tags
  values <- values[is.finite(values)]
  if (!length(values)) return(NULL)
  quantiles <- stats::quantile(values, c(.05, .25, .5, .75, .95), names = FALSE)
  position <- if (logarithmic) log1p(quantiles) else quantiles
  range <- max(1, position[5L] - position[1L])
  position <- (position - position[1L]) / range * 100
  t$div(class = "mini-distribution",
    t$p(t$strong(chat_explorer_number(round(quantiles[3L], 1))), paste("median", label)),
    t$div(class = "mini-box", `aria-hidden` = "true",
      t$span(class = "mini-box-fill", style = sprintf("left:%.3f%%;width:%.3f%%",
        position[2L], position[4L] - position[2L])),
      t$span(class = "mini-median", style = sprintf("left:%.3f%%", position[3L]))),
    t$div(class = "mini-axis", t$span(chat_explorer_number(round(quantiles[1L], 1))),
          t$span(paste(chat_explorer_number(round(quantiles[5L], 1)), label))))
}

chat_explorer_preview_keywords <- function(data, words) {
  t <- shiny::tags
  keys <- utils::head(names(words$counts), 2L)
  if (!length(keys)) return(NULL)
  text <- data$Flat[words$rows]
  t$div(class = "mini-keywords", lapply(keys, function(key) {
    matches <- which(stringi::stri_detect_fixed(text, key, case_insensitive = TRUE))
    matches <- matches[unique(round(seq(1, max(1, length(matches)), length.out = min(24L, length(matches)))))]
    t$div(t$span(key),
      t$div(class = "mini-key-track", `aria-hidden` = "true", lapply(matches, function(i) {
        t$span(style = sprintf("left:%.3f%%", 100 * (i - 1L) / max(1L, length(text) - 1L)))
      })))
  }))
}

chat_explorer_preview_locations <- function(data) {
  if (!any(!is.na(data$Location))) return(NULL)
  points <- tryCatch(suppressWarnings(plot_locations(data[!is.na(data$Location), , drop = FALSE],
    return_data = TRUE)), error = function(e) NULL)
  if (is.null(points) || !nrow(points)) return(NULL)
  t <- shiny::tags
  selected <- unique(round(seq(1, nrow(points), length.out = min(nrow(points), 80L))))
  t$div(class = "mini-location", role = "img", `aria-label` = paste(nrow(points), "shared locations"),
    lapply(selected, function(i) t$span(style = sprintf("left:%.3f%%;top:%.3f%%",
      2 + 96 * (points$Lon[i] + 180) / 360, 4 + 92 * (90 - points$Lat[i]) / 180))),
    t$b(paste(chat_explorer_number(nrow(points)), "locations")))
}

chat_explorer_previews <- function(data, days, view, views, plots, words) {
  t <- shiny::tags
  ordered <- data[data$TimeOrder, , drop = FALSE]
  senders <- as.character(ordered$Sender)
  previous <- network_reply_targets(senders, FALSE)
  switched <- which(!is.na(previous) & !is.na(senders) & previous != senders)
  replies <- table(paste(senders[switched], previous[switched], sep = " \u2192 "))
  reply_minutes <- diff(as.numeric(ordered$DateTime))[switched - 1L] / 60
  token_history <- chat_explorer_history_data(data, days, "Tokens")$counts

  preview <- function(name, spec) {
    switch(name,
      "Messages" = chat_explorer_preview_bars(table(data$Sender), "messages"),
      "Tokens over time" = chat_explorer_preview_timeline(cumsum(token_history), cumulative = TRUE),
      "Message length" = chat_explorer_preview_distribution(data$TokCount, "tokens"),
      "Reply times" = chat_explorer_preview_distribution(reply_minutes, "min", logarithmic = TRUE),
      "Reply network" = chat_explorer_preview_bars(replies, "replies"),
      "Mention network" = {
        if (is.list(data$Mentions)) {
          people <- unique(as.character(data$Sender))
          counts <- network_mention_counts(data, people, people)
          edges <- stats::setNames(counts$n, paste(counts$Sender, counts$AnsweredTo, sep = " \u2192 "))
          chat_explorer_preview_bars(edges, "mentions")
        }
      },
      "Activity network" = chat_explorer_preview_timeline(cumsum(token_history), cumulative = TRUE),
      "Word cloud" = {
        counts <- utils::head(words$counts, 9L)
        if (length(counts)) t$div(class = "mini-cloud", lapply(seq_along(counts), function(i) {
          t$span(style = sprintf("font-size:%.1fpx", 11 + 12 * sqrt(counts[i] / max(counts))), names(counts)[i])
        }))
      },
      "Keyword dispersion" = chat_explorer_preview_keywords(data, words),
      "Locations" = chat_explorer_preview_locations(data),
      {
        field <- if (name == "Emoji") "Emoji" else spec$field
        chat_explorer_preview_bars(table(chat_explorer_field_values(data, field)))
      })
  }

  network_modes <- c("Reply network" = "reply", "Mention network" = "mention", "Activity network" = "timeline")
  cards <- unlist(lapply(names(plots), function(name) {
    if (name == "Network") names(network_modes) else name
  }), use.names = FALSE)
  t$div(class = "preview-grid", lapply(cards, function(name) {
    network <- name %in% names(network_modes)
    chart <- if (network) "Network" else name
    spec <- plots[[chart]]
    icon <- switch(name, "Mention network" = "at", "Activity network" = "share-nodes", spec$icon)
    requires_raw <- isTRUE(spec$raw) && view != "raw"
    content <- if (requires_raw) t$p(class = "preview-note", "Available in Raw view")
      else preview(name, spec)
    if (is.null(content)) content <- t$p(class = "preview-note", "No matching messages for this chart")
    t$article(class = "preview-card",
      t$div(class = "preview-title", t$span(class = "preview-icon", shiny::icon(icon)), t$h3(name)),
      t$div(class = "preview-content", content),
      chat_explorer_chart_link(chart, raw = requires_raw, enabled = !requires_raw || "raw" %in% views,
                               network_mode = if (network) unname(network_modes[name]), title = name))
  }))
}
