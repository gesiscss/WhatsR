#' @title Distribution of Tokens over time
#' @description Summarizes the distribution of user-generated tokens over time
#' @param data A 'WhatsApp' chat log parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names A vector of author names that the plots will be restricted to.
#' @param names_col Name of the column used for sender filtering and plot labels. Use "Sender_anon" for anonymized labels when the chat was parsed with anonymize = "add". Default is "Sender".
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param plot "cumsum" (default) shows running totals per sender from the start of the selection. "alltime" shows one point per message with a known token count at its UTC timestamp. Other options are "year", "month", "day", "hour" and "heatmap". The month view pools each calendar month across all selected years.
#' @param return_data If TRUE, returns the subset data frame. The cumsum result adds a total column with the running token count per sender. Default is FALSE.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @import ggplot2
#' @importFrom dplyr %>%
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom methods is
#' @export
#' @return A summary of tokens over time. Returned rows are ordered by message timestamp, preserving input order for ties.
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_tokens_over_time(data)

############# Tokens over time
plot_tokens_over_time <- function(data,
                                  names = "all",
                                  names_col = "Sender",
                                  starttime = "1960-01-01 00:00",
                                  endtime = "2200-01-01 00:00",
                                  plot = "cumsum",
                                  return_data = FALSE,
                                  exclude_sm = FALSE) {

  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  DateTime <- TokCount <- Sender <- Period <- total <- year <- day <- hour <- `Number of Tokens` <- NULL

  # catching bad params

  # checking data
  if (!is.data.frame(data)) {stop("'data' must be a dataframe parsed with parse_chat()")}
  if (nrow(data) == 0) stop("No messages available for the token timeline.", call. = FALSE)
  if (!is.character(names_col) || length(names_col) != 1 || !names_col %in% colnames(data)) stop("'names_col' must name a sender column in data")
  sender_levels <- sort(unique(as.character(data[[names_col]])))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

  # start- and endtime are convertable to POSIXct
  if (is.character(starttime) == FALSE | is.na(as.POSIXct(starttime,tz = "UTC"))) stop("starttime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (is.character(endtime) == FALSE | is.na(as.POSIXct(endtime,tz = "UTC"))) stop("endtime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (as.POSIXct(starttime,tz = "UTC") >= as.POSIXct(endtime,tz = "UTC")) stop("starttime has to be before endtime.")

  # return_data must be bool
  if (!is.logical(return_data)) stop("'return_data' has to be either TRUE or FALSE.")

  # plot must be one of the the preset options
  plot <- match.arg(plot, c("cumsum", "alltime", "year", "month", "day", "hour", "heatmap"))

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("exclude_sm has to be either TRUE or FALSE.")

  # setting starttime
  if (as.POSIXct(starttime,tz = "UTC") <= min(data$DateTime, na.rm = TRUE)) {
    starttime <- min(data$DateTime, na.rm = TRUE)
  } else {
    starttime <- as.POSIXct(starttime,tz = "UTC")
  }

  # setting endtime
  if (as.POSIXct(endtime,tz = "UTC") >= max(data$DateTime, na.rm = TRUE)) {
    endtime <- max(data$DateTime, na.rm = TRUE)
  } else {
    endtime <- as.POSIXct(endtime,tz = "UTC")
  }

  # Apply sender, timestamp, and system-message filters before computing totals.
  keep <- !is.na(data$DateTime) & data$DateTime >= starttime & data$DateTime <= endtime
  if (!identical(names, "all")) keep <- keep & data[[names_col]] %in% names
  if (exclude_sm) keep <- keep & !is_chat_system_message(data)
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0) stop("No messages available for the token timeline after filtering.", call. = FALSE)
  if (all(is.na(data$TokCount))) stop("No token counts available in the selected messages.", call. = FALSE)
  time_label <- paste0(format(starttime, "%Y-%m-%d %H:%M", tz = "UTC"), " to ",
                       format(endtime, "%Y-%m-%d %H:%M", tz = "UTC"), " UTC")
  plot_theme <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          panel.grid.minor = element_blank())

  # Order selected messages by timestamp and keep the input order for ties.
  data <- data[order(data$DateTime, seq_len(nrow(data))), , drop = FALSE]

  # The selected sender column drives the plot and the returned summary.
  data$Sender <- data[[names_col]]

  # building helper dataframe
  helperframe <- data[, c("DateTime", "Sender", "TokCount")]

  # creating time data
  utc <- as.POSIXlt(helperframe$DateTime, tz = "UTC")
  helperframe$hour <- utc$hour
  helperframe$year <- utc$year + 1900
  helperframe$day <- chat_weekday(utc)

  if (plot == "cumsum") {
    counts <- helperframe$TokCount
    counts[is.na(counts)] <- 0
    helperframe$total <- stats::ave(counts, helperframe$Sender, FUN = cumsum)
    observed <- helperframe[!is.na(helperframe$TokCount), , drop = FALSE]

    out <- ggplot(observed, aes(x = DateTime, y = total, colour = Sender)) +
      geom_step(direction = "hv", linewidth = 0.8) +
      geom_point(size = 1.6) +
      scale_colour_manual(values = sender_palette) +
      scale_x_datetime(timezone = "UTC") +
      labs(title = "Cumulative tokens", subtitle = time_label,
           x = NULL, y = "Tokens", colour = "Sender") +
      plot_theme
  }

  if (plot == "alltime") {
    observed <- helperframe[!is.na(helperframe$TokCount), , drop = FALSE]
    out <- ggplot(observed, aes(x = DateTime, y = TokCount, colour = Sender)) +
      geom_point(size = 1.4, alpha = 0.65) +
      scale_colour_manual(values = sender_palette) +
      scale_x_datetime(timezone = "UTC") +
      facet_wrap(~Sender, ncol = 2) +
      plot_theme +
      theme(legend.position = "none", strip.text = element_text(face = "bold"),
            strip.background = element_rect(fill = "grey95", colour = NA),
            panel.spacing = unit(0.6, "cm")) +
      labs(title = "Tokens per message by sender", subtitle = time_label,
           x = "Date (UTC)", y = "Tokens per message")
  }

  if (plot %in% c("year", "month", "day", "hour")) {
    # Sum each sender's messages before dodging a single bar per period.
    period <- switch(plot,
      year = factor(helperframe$year),
      month = factor(utc$mon + 1L, levels = 1:12, labels = month.name),
      day = factor(helperframe$day, levels = chat_weekday_names[c(2:7, 1L)]),
      hour = factor(helperframe$hour, levels = 0:23)
    )
    keep <- !is.na(helperframe$TokCount)
    totals <- stats::aggregate(TokCount ~ Period + Sender,
      data.frame(Period = period[keep], helperframe[keep, ]), sum)
    label <- switch(plot, year = "Year", month = "Month",
                    day = "Weekday", hour = "Hour of day (UTC)")
    out <- ggplot(totals, aes(Period, TokCount, fill = Sender)) +
      geom_col(position = position_dodge(preserve = "single")) +
      scale_x_discrete(limits = levels(period), drop = FALSE,
                       guide = whatsR_axis_guide(levels(period))) +
      scale_fill_manual(values = sender_palette) +
      plot_theme +
      labs(title = paste("Tokens by", tolower(label)), subtitle = time_label,
           x = label, y = "Tokens")
  }

  if (plot == "heatmap") {
    # TODO: Add option in the dataframe shaper to average and median instead of summarize?

    # shaping dataframe
    helperframe <- helperframe %>%
      group_by(day, hour) %>%
      summarise("Number of Tokens" = sum(TokCount, na.rm = TRUE))

    helperframe$day <- heatmap_weekday(helperframe$day)

    # plotting Heatmap
    out <- ggplot(helperframe, aes(hour, day)) +
      geom_tile(aes(fill = `Number of Tokens`), colour = "white", linewidth = 0.2, width=1) +
      labs(
        title = "Tokens by Weekday and Hour",
        subtitle = time_label,
        x = "",
        y = ""
      ) +
      scale_fill_viridis_c() +
      scale_y_discrete(drop = FALSE, expand = expansion(add = 0.5)) +
      coord_fixed() +
      plot_theme +
      theme(
        axis.text.x = element_text(angle = 0),
        axis.ticks.x = element_blank(),
        legend.position = "bottom",
        legend.key.width = unit(2, "cm"),
        panel.grid = element_blank()
      ) +
      scale_x_continuous(
        breaks = seq(0, 22, by = 2),
        limits = c(-0.5, 23.5), expand = expansion(mult = 0),
        labels = sprintf("%02d:00", seq(0, 22, by = 2))
      )
  }

  # printing output
  print(out)

  # returning data and/or output
  if (return_data == TRUE) {
    return(as.data.frame(helperframe))
  } else {
    return(out)
  }
}

# Estimate crowding from label display widths, then let the guide drop overlaps
# that still occur on narrow devices.
whatsR_axis_guide <- function(labels) {
  widths <- nchar(unique(as.character(labels)), type = "width", keepNA = FALSE)
  crowded <- sum(widths + 2L) > 75L
  guide_axis(angle = if (crowded) 45 else 0, check.overlap = TRUE)
}
