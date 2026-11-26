#' @title Distribution of Tokens over time
#' @description Summarizes the distribution of user-generated tokens over time
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}} with parameters anonymize = FALSE or anonymize = "add".
#' @param names A vector of author names that the plots will be restricted to.
#' @param names_col Name of the column used for sender filtering and plot labels. Use "Sender_anon" for anonymized labels when the chat was parsed with anonymize = "add". Default is "Sender".
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param plot Type of plot to be returned. Options are "year", "day", "hour", "heatmap" and "alltime". The "alltime" view shows non-cumulative token totals per sender in daily, weekly, or monthly bins, chosen from the selected time span. Default is "alltime".
#' @param return_data If TRUE, returns the subset data frame. Default is FALSE.
#' @param exclude_sm If TRUE, excludes the 'WhatsApp' system messages from the descriptive statistics. Default is FALSE.
#' @import ggplot2
#' @importFrom anytime anytime
#' @importFrom dplyr %>%
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom methods is
#' @export
#' @return A summary of tokens over time. Input will be ordered by TimeOrder column.
#' @examples
#' data <- readRDS(system.file("ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_tokens_over_time(data)

############# Tokens over time
plot_tokens_over_time <- function(data,
                                  names = "all",
                                  names_col = "Sender",
                                  starttime = "1960-01-01 00:00",
                                  endtime = "2200-01-01 00:00",
                                  plot = "alltime",
                                  return_data = FALSE,
                                  exclude_sm = FALSE) {

  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  DateTime <- TokCount <- Sender <- year <- day <- hour <- `Number of Tokens` <- NULL

  # catching bad params

  # checking data
  if (!is.data.frame(data)) {stop("'data' must be a dataframe parsed with parse_chat()")}
  if (nrow(data) == 0) stop("No messages available for the token timeline.", call. = FALSE)
  if (!is.numeric(data$TimeOrder)) {stop("'TimeOrder' must be a numeric column in input dataframe")}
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
  if (any(!plot %in% c("year", "day", "hour", "heatmap", "alltime"))) stop("The plot type has to be 'year', 'day', 'hour', 'heatmap' or 'alltime'.")

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("exclude_sm has to be either TRUE or FALSE.")

  # setting starttime
  if (as.POSIXct(starttime,tz = "UTC") <= min(data$DateTime)) {
    starttime <- min(data$DateTime)
  } else {
    starttime <- as.POSIXct(starttime,tz = "UTC")
  }

  # setting endtime
  if (as.POSIXct(endtime,tz = "UTC") >= max(data$DateTime)) {
    endtime <- max(data$DateTime)
  } else {
    endtime <- as.POSIXct(endtime,tz = "UTC")
  }

  # setting names argument
  if (length(names) == 1 && names == "all") {
    if (exclude_sm == TRUE) {
      # All names in the dataframe except System Messages
      names <- unique(data[[names_col]])[unique(data[[names_col]]) != "WhatsApp System Message"]

      # dropping empty levels
      if (is.factor(names)) {
        names <- droplevels(names)
      }
    } else {
      # including system messages
      names <- unique(data[[names_col]])
    }
  }

  # limiting data to time and namescope
  data <- data[is.element(data[[names_col]], names) & data$DateTime >= starttime & data$DateTime <= endtime, ]
  if (nrow(data) == 0) stop("No messages available for the token timeline after filtering.", call. = FALSE)
  if (all(is.na(data$TokCount))) stop("No token counts available in the selected messages.", call. = FALSE)
  time_label <- paste0(format(starttime, "%Y-%m-%d %H:%M", tz = "UTC"), " to ",
                       format(endtime, "%Y-%m-%d %H:%M", tz = "UTC"), " UTC")
  plot_theme <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          panel.grid.minor = element_blank())

  # Ordering data by TimeOrder
  data <- data[order(data$TimeOrder),]

  # The selected sender column drives the plot and the returned summary.
  data$Sender <- data[[names_col]]

  # building helper dataframe
  helperframe <- data[, c("DateTime", "Sender", "TokCount")]

  # creating time data
  helperframe$hour <- as.POSIXlt(helperframe$DateTime,tz="UTC")$hour
  helperframe$year <- as.POSIXlt(helperframe$DateTime,tz="UTC")$year + 1900
  helperframe$day <- weekdays(as.POSIXlt(helperframe$DateTime,tz="UTC"), abbreviate = FALSE)

  # Non-cumulative activity by sender; bin size adapts to the selected span.
  if (plot == "alltime") {
    Plottingframe <- helperframe[!is.na(helperframe$TokCount), , drop = FALSE]
    span_days <- as.numeric(difftime(max(Plottingframe$DateTime),
                                     min(Plottingframe$DateTime), units = "days"))
    period <- if (span_days <= 60) "day" else if (span_days <= 730) "week" else "month"
    Plottingframe$Period <- lubridate::floor_date(Plottingframe$DateTime, unit = period,
                                                  week_start = 1)
    totals <- aggregate(TokCount ~ Period + Sender, Plottingframe, sum)
    colnames(totals)[3] <- "Tokens"
    totals$Sender <- as.character(totals$Sender)
    bins <- seq(min(totals$Period), max(totals$Period), by = period)
    all_periods <- expand.grid(Period = bins, Sender = unique(as.character(data$Sender)),
                               KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    Plottingframe <- merge(all_periods, totals, by = c("Period", "Sender"), all.x = TRUE)
    Plottingframe$Tokens[is.na(Plottingframe$Tokens)] <- 0
    Plottingframe <- Plottingframe[order(Plottingframe$Sender, Plottingframe$Period), ]

    out <- ggplot(Plottingframe, aes(x = Period, y = Tokens, fill = Sender)) +
      geom_area(alpha = 0.8, colour = "grey30", linewidth = 0.15) +
      scale_fill_manual(values = sender_palette) +
      facet_wrap(~Sender, ncol = 2) +
      plot_theme +
      theme(legend.position = "none", strip.text = element_text(face = "bold"),
            strip.background = element_rect(fill = "grey95", colour = NA),
            panel.spacing = unit(0.6, "cm")) +
      labs(title = "Tokens over time by sender", subtitle = time_label,
           x = "Date (UTC)", y = paste("Tokens per", period),
           caption = paste("Non-cumulative", period, "totals; empty periods within the selected chat span are zero."))
    if (length(bins) == 1) out <- out + geom_point(size = 2)
  }

  # barchart by year
  if (plot == "year") {

    # removing NAs for plotting
    Plottingframe <- helperframe[!is.na(helperframe$TokCount),]

    # plotting by year
    out <- ggplot(Plottingframe, aes(x = as.factor(year), y = TokCount, color = Sender, fill = Sender)) +
      plot_theme +
      geom_bar(stat = "identity") +
      scale_color_manual(values = sender_palette) +
      scale_fill_manual(values = sender_palette) +
      labs(
        title = "Tokens by Years",
        subtitle = time_label
      ) +
      xlab("Year") #+
    # scale_x_discrete(limits = as.factor(unique(helperframe$year)))
  }

  # barchart per day
  if (plot == "day") {

    # removing NAs for plotting
    Plottingframe <- helperframe[!is.na(helperframe$TokCount),]

    # plotting by weekday
    out <- ggplot(Plottingframe, aes(x = day, y = TokCount, color = Sender, fill = Sender)) +
      plot_theme +
      geom_bar(stat = "identity") +
      scale_color_manual(values = sender_palette) +
      scale_fill_manual(values = sender_palette) +
      labs(
        title = "Tokens by day of the week",
        subtitle = time_label
      ) +
      xlab("Weekday") +
      scale_x_discrete(limits = as.factor(c(
        "Monday",
        "Tuesday",
        "Wednesday",
        "Thursday",
        "Friday",
        "Saturday",
        "Sunday"
      )))
  }


  if (plot == "hour") {

    # preprocessing hour variable
    helperframe$hour <- factor(helperframe$hour, levels = c(1:23, 0))

    # removing NAs for plotting
    Plottingframe <- helperframe[!is.na(helperframe$TokCount),]
    Plottingframe$hour <- factor(Plottingframe$hour, levels = c(1:23, 0))

    # plotting by hour
    out <- ggplot(Plottingframe, aes(x = hour, y = TokCount, color = Sender, fill = Sender)) +
      plot_theme +
      geom_bar(stat = "identity") +
      scale_color_manual(values = sender_palette) +
      scale_fill_manual(values = sender_palette) +
      labs(
        title = "Tokens by hour of the day",
        subtitle = time_label
      ) +
      xlab("Hour of Day") +
      scale_x_discrete(drop = FALSE)

  }


  if (plot == "heatmap") {
    # TODO: Add option in the dataframe shaper to average and median instead of summarize?

    # shaping dataframe
    helperframe <- helperframe %>%
      group_by(day, hour) %>%
      summarise("Number of Tokens" = sum(TokCount, na.rm = TRUE))

    # factor ordering
    weekdays <- rev(c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"))

    # transalte to english for better compatibility
    helperframe$day <- mgsub(helperframe$day,
      pattern = c("Sonntag", "Samstag", "Freitag", "Donnerstag", "Mittwoch", "Dienstag", "Montag"),
      replacement = weekdays
    )

    helperframe$day <- as.factor(helperframe$day)

    if (sum(weekdays %in% levels(helperframe$day)) == 7) {
      helperframe$day <- factor(helperframe$day, levels = weekdays)
    } else {
      helperframe$day <- factor(helperframe$day, c(levels(helperframe$day), weekdays[!weekdays %in% levels(helperframe$day)]))
      helperframe$day <- factor(helperframe$day, levels = weekdays)
    }

    # plotting Heatmap
    out <- ggplot(helperframe, aes(hour, day)) +
      geom_tile(aes(fill = `Number of Tokens`), colour = "white", linewidth = 0.2, width=1) +
      labs(
        title = "Tokens by Weekday and Hour",
        subtitle = time_label,
        caption = "Blank cells indicate no observed messages; zero is a measured token total.",
        x = "",
        y = ""
      ) +
      scale_fill_viridis_c() +
      scale_y_discrete(drop = FALSE) +
      plot_theme +
      theme(
        axis.text.x = element_text(angle = 0),
        axis.ticks.x = element_blank(),
        legend.position = "bottom",
        legend.key.width = unit(2, "cm"),
        panel.grid = element_blank()
      ) +
      coord_equal() +
      scale_x_continuous(
        breaks = seq(0, 22, by = 2),
        limits = c(-0.5, 23.5),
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
