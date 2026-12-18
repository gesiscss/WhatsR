#' @title Visualizing the number of sent messages per person in 'WhatsApp' chat logs
#' @description Plots summarizing the amount of messages per person
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   WhatsR calculates the results as if excluded senders had never participated.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param plot Type of plot to be returned, options are "bar", "cumsum", "heatmap" and "pie". Default is "bar".
#' @param return_data If TRUE, returns the subset data frame. Default is FALSE.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @import ggplot2
#' @importFrom dplyr %>%
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom methods is
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
#' @export
#' @return Plots summarizing the number of messages per person
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_messages(data)
#'
######## overall amount of messages per person
plot_messages <- function(data,
                          names = "all",
                          starttime = "1960-01-01 00:00",
                          endtime = "2200-01-01 00:00",
                          plot = "bar",
                          return_data = FALSE,
                          exclude_sm = FALSE,
                          tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)

  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  Var1 <- Freq <- DateTime <- total <- Sender <- day <- hour <- `Number of Messages` <- NULL

  # catching bad params

  # checking data
  require_chat_columns(data, c("DateTime", "Sender"))
  if (nrow(data) == 0) stop("No messages available for message plotting.", call. = FALSE)
  sender_levels <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

  bounds <- chat_bounds(starttime, endtime, tz)
  starttime <- max(bounds[1L], min(data$DateTime, na.rm = TRUE))
  endtime <- min(bounds[2L], max(data$DateTime, na.rm = TRUE))

  # return_data must be bool
  if (!is.logical(return_data)) stop("return_data has to be either TRUE or FALSE.")

  # plot must be one of the the preset options
  if (any(!plot %in% c("heatmap", "cumsum", "bar", "pie"))) stop("The plot type has to be heatmap, cumsum, bar or pie.")

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("exclude_sm has to be either TRUE or FALSE.")


  # setting names argument
  if (length(names) == 1 && names == "all") {
    if (exclude_sm == TRUE) {
      # All names in the dataframe except System Messages
      names <- unique(data$Sender)[unique(data$Sender) != "WhatsApp System Message"]

      # dropping empty levels
      if (is.factor(names)) {
        names <- droplevels(names)
      }
    } else {
      # including system messages
      names <- unique(data$Sender)
    }
  }

  # reducing to name and timescope
  keep <- !is.na(data$DateTime) & is.element(data$Sender, names) & data$DateTime >= starttime & data$DateTime <= endtime
  if (exclude_sm) keep <- keep & !is_chat_system_message(data)
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0) stop("No messages available for message plotting after filtering.", call. = FALSE)
  # Count only senders still present after filtering, ignoring unused factor levels.
  if (plot %in% c("bar", "pie") || (plot == "cumsum" && return_data)) {
    counts <- as.data.frame(table(as.character(data$Sender)))
  }
  time_label <- chat_period_label(starttime, endtime, tz)
  plot_theme <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          panel.grid.minor = element_blank())

  if (plot == "bar") {
    # Sender labels already identify each bar; avoid a redundant legend.
    output <- ggplot(counts, aes(x = stats::reorder(Var1, Freq), y = Freq, fill = Var1)) +
      geom_col(width = 0.72) +
      coord_flip() +
      scale_fill_manual(values = sender_palette) +
      labs(title = "Messages by sender", subtitle = time_label,
           x = NULL, y = "Messages") +
      plot_theme +
      theme(panel.grid.major.y = element_blank(), legend.position = "none")


    # printing
    print(output)
  }

  if (plot == "cumsum") {
    data <- data[with(data, order(data$Sender, data$DateTime)), ]
    data <- cbind(data, MessageCount = rep(1, dim(data)[1]))

    data$total <- stats::ave(data$MessageCount, data$Sender, FUN = cumsum)

    output <- ggplot(data, aes(x = DateTime, y = total, color = Sender)) +
      geom_step(direction = "hv", linewidth = 0.8) +
      geom_point(size = 1.6) +
      scale_color_manual(values = sender_palette) +
      labs(title = "Cumulative messages", subtitle = time_label,
           x = NULL, y = "Messages", color = "Sender") +
      plot_theme

    # printing
    print(output)
  }

  if (plot == "pie") {
    # creating piechart
    output <- ggplot(counts, aes(x = "", y = Freq, fill = Var1)) +
      geom_col(width = 1) +
      coord_polar("y", start = 0) +
      scale_fill_manual(values = sender_palette) +
      labs(fill = "Sender", title = "Share of messages", subtitle = time_label,
           x = NULL, y = NULL) +
      theme_void(base_size = 12) +
      theme(plot.title = element_text(face = "bold"),
            plot.subtitle = element_text(colour = "grey35"))

    # printing
    print(output)
  }

  if (plot == "heatmap") {
    # creating time data
    data <- cbind(data, MessageCount = rep(1, dim(data)[1]))
    NewFrame <- data[, c("DateTime", "Sender", "MessageCount")]
    local_time <- as.POSIXlt(NewFrame$DateTime, tz = tz)
    NewFrame$hour <- local_time$hour
    NewFrame$year <- local_time$year + 1900
    NewFrame$day <- chat_weekday(local_time)

    # shaping dataframe
    helperframe2 <- NewFrame %>%
      group_by(day, hour) %>%
      summarise("Number of Messages" = n(), .groups = "drop")

    helperframe2$day <- heatmap_weekday(helperframe2$day)

    # plotting Heatmap
    output <- ggplot(helperframe2, aes(hour, day)) +
      geom_tile(aes(fill = `Number of Messages`), colour = "white", linewidth = 0.2, width = 1) +
      labs(title = "Messages by weekday and hour", subtitle = time_label,
           x = paste0("Hour (", tz, ")"), y = NULL) +
      scale_fill_viridis_c(name = "Messages", option = "D") +
      scale_y_discrete(drop = FALSE, expand = expansion(add = 0.5)) +
      coord_fixed() +
      plot_theme +
      theme(
        axis.text.x = element_text(angle = 0),
        axis.ticks.x = element_blank(),
        legend.position = "bottom",
        panel.grid = element_blank()
      ) +
      scale_x_continuous(
        breaks = seq(0, 22, by = 2),
        limits = c(-0.5, 23.5), expand = expansion(mult = 0),
        labels = sprintf("%02d:00", seq(0, 22, by = 2))
      )

    print(output)
  }

  # returning data if desired
  if (return_data == TRUE) {
    if (plot == "heatmap") {
      # returning
      return(as.data.frame(helperframe2))
    } else {
      return(counts)
    }
  } else {
    return(output)
  }
}
