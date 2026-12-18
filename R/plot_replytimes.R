#' @title Visualizing replytimes in 'WhatsApp' chat logs
#' @description Visualizes the reply times and reaction times to messages per author
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   WhatsR removes other senders before calculating reply times. If Alice,
#'   Bob and Carla post in that order, excluding Bob measures Carla's reply
#'   from Alice's message. Removing a sender can also merge message streaks.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param return_data If TRUE, returns a data frame of response times extracted from the chat for more elaborate plotting. Default is FALSE.
#' @param aggregate_sessions If TRUE, concurrent messages of the same author are aggregated into one session. Default is TRUE.
#' @param plot Type of plot to be returned, options are "box" and "heatmap".
#' @param type If "replytime", plots display how much time it takes authors to reply to previous message, if "reactiontime", plots display how much time it takes for authors to get responded to.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the data. Default is FALSE.
#' @import ggplot2
#' @importFrom data.table .I
#' @importFrom data.table .N
#' @importFrom data.table rleid
#' @importFrom data.table :=
#' @importFrom data.table data.table
#' @importFrom dplyr %>%
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom methods is
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
#' @export
#' @return Plots for Replytimes or Reactiontimes of authors. Input will be ordered by TimeOrder column.
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_replytimes(data)

############## Looking at response times between messages
plot_replytimes <- function(data,
                            names = "all",
                            starttime = "1960-01-01 00:00",
                            endtime = "2200-01-01 00:00",
                            return_data = FALSE,
                            aggregate_sessions = TRUE,
                            plot = "box",
                            type = "replytime",
                            exclude_sm = FALSE,
                            tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)

  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  `.` <- Sender <- ReactionTime <- day <- hour <- median <- `Median Reply time` <- NULL

  # catching bad params

  # checking data
  require_chat_columns(data, c("DateTime", "Sender", "TimeOrder"))
  if (nrow(data) == 0) stop("No messages available for reply-time plotting.", call. = FALSE)
  sender_levels <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)
  if (!is.numeric(data$TimeOrder)) {stop("'TimeOrder' must be a numeric column in input dataframe")}

  bounds <- chat_bounds(starttime, endtime, tz)
  starttime <- max(bounds[1L], min(data$DateTime, na.rm = TRUE))
  endtime <- min(bounds[2L], max(data$DateTime, na.rm = TRUE))

  # return_data must be bool
  if (!is.logical(return_data)) stop("'return_data' has to be either TRUE or FALSE.")

  # aggregate_sessions must be bool
  if (!is.logical(aggregate_sessions)) stop("aggregate_sessions has to be either TRUE or FALSE.")

  # plot must be one of the the preset options
  if (any(!plot %in% c("box", "heatmap"))) stop("The plot type has to be 'box', 'dist' or 'heatmap'.")

  # type must be one of the the preset options
  if (any(!type %in% c("replytime", "reactiontime"))) stop("Type has to be replytime or reactiontime.")

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("exclude_sm has to be either TRUE or FALSE.")


  # checking names
  if (length(names) < 2 & names[1] != "all") {
    stop("At least two names have to be provided To compute reply times")
  }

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

  # limiting data to time and namescope
  keep <- !is.na(data$DateTime) & is.element(data$Sender, names) & data$DateTime >= starttime & data$DateTime <= endtime
  if (exclude_sm) keep <- keep & !is_chat_system_message(data)
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0) stop("No messages available for reply-time plotting after filtering.", call. = FALSE)
  time_label <- chat_period_label(starttime, endtime, tz)
  plot_theme <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          panel.grid.minor = element_blank())

  # TimeOrder is a permutation of row positions, not a chronological rank.
  # Keep the original row order when timestamps are equal.
  data <- data[order(data$DateTime, seq_len(nrow(data))), ]

  # aggregating sessions into messages
  if (aggregate_sessions == TRUE) {
    # finding start and end postions of streaks
    streaks <- data.table(data$Sender)[, .(start = .I[1], end = .I[.N]), by = rleid(data$Sender)][, rleid := NULL][]

    # we can find start and endtimes of streaks
    Starttime <- data$DateTime[streaks$start]
    Endtime <- data$DateTime[streaks$end]

    # computing time differences for sessions
    Sessionlength <- difftime(Endtime, Starttime, units = "mins")

    # What we need now is a vector of sender names in the right order but without repetitions
    Sessionframe <- cbind.data.frame(
      Sender = rle(as.character(data$Sender))$values,
      Starttime = Starttime,
      Endtime = Endtime,
      MessageAmount = rle(as.character(data$Sender))$lengths,
      Duration = Sessionlength
    )

    # creating new vector for computing the timediff since the last message of another person
    Replytime <- vector()

    # computing duration of sessions of messages from the same sender
    for (i in seq_along(Sessionframe$Starttime)) {
      if (i == 1) {
        Replytime[i] <- NA
      }

      if (i != 1) {
        Replytime[i] <- difftime(Sessionframe$Starttime[i], Sessionframe$Endtime[i - 1], units = "mins")
      }
    }

    # putting Replytimes into the new dataframe:
    Sessionframe <- cbind.data.frame(Sessionframe,
      ReactionTime = Replytime
    )
  } else {
    # building frame without sessions
    Sessionframe <- cbind.data.frame(
      Sender = data$Sender,
      Starttime = data$DateTime,
      Endtime = data$DateTime,
      Messageamount = 1,
      Duration = 0
    )

    # computing replytime
    # creating new vector for computing the timediff since the last message of another person
    Replytime <- vector()

    # computing duration of sessions of messages from the same sender
    for (i in seq_along(Sessionframe$Starttime)) {
      if (i == 1) {
        Replytime[i] <- NA
      }

      if (i != 1) {
        Replytime[i] <- difftime(Sessionframe$Starttime[i], Sessionframe$Endtime[i - 1], units = "mins")
      }
    }

    # putting Replytimes into the new dataframe:
    Sessionframe <- cbind.data.frame(Sessionframe,
      ReactionTime = Replytime
    )
  }

  if (nrow(Sessionframe) < 2) stop("No reply intervals available in the selected messages.", call. = FALSE)

  # Add a column idicating how long it took for the message to be replied to
  RepliedToAfter <- c(Sessionframe$ReactionTime[-1], NA)

  # Adding it to the sessionframe
  Sessionframe <- cbind.data.frame(
    Sessionframe,
    RepliedToAfter
  )

  # TODO: Only do the subsetting here?

  if (plot == "box") {
    if (type == "replytime") {

      # removing NA values before plotting
      Plottingframe <- Sessionframe[!is.na(Sessionframe$ReactionTime),]

      # Distribution of response times per person (logscale)
      out <- ggplot(Plottingframe, aes(x = Sender, y = log(ReactionTime + 1), fill = Sender)) +
        geom_boxplot(width = 0.6, linewidth = 0.65, colour = "black") +
        scale_fill_manual(values = sender_palette) +
        coord_flip() +
        labs(title = "Time to reply by sender", subtitle = time_label,
             x = NULL, y = "log(minutes + 1)") +
        plot_theme +
        theme(panel.grid.major.y = element_blank(), legend.position = "none")
    }

    if (type == "reactiontime") {

      # removing NA values before plotting
      Plottingframe <- Sessionframe[!is.na(Sessionframe$RepliedToAfter),]

      # Distribution of responsetimes per person (logscale)
      out <- ggplot(Plottingframe, aes(x = Sender, y = log(RepliedToAfter + 1), fill = Sender)) +
        geom_boxplot(width = 0.6, linewidth = 0.65, colour = "black") +
        scale_fill_manual(values = sender_palette) +
        coord_flip() +
        labs(title = "Time until response by sender", subtitle = time_label,
             x = NULL, y = "log(minutes + 1)") +
        plot_theme +
        theme(panel.grid.major.y = element_blank(), legend.position = "none")
    }
  }

  if (plot == "heatmap") {
    NewFrame <- Sessionframe[c("ReactionTime", "RepliedToAfter")]

    # A reply starts with the first message. Waiting for a response starts with the last.
    event_time <- if (type == "replytime") Sessionframe$Starttime else Sessionframe$Endtime
    local_time <- as.POSIXlt(event_time, tz = tz)
    NewFrame$hour <- local_time$hour
    NewFrame$year <- local_time$year + 1900
    NewFrame$day <- chat_weekday(local_time)


    # shaping dataframe
    if (type == "replytime") {
      helperframe2 <- NewFrame %>%
        group_by(day, hour) %>%
        summarise("Median Reply time" = median(ReactionTime, na.rm = TRUE), .groups = "drop")
    }

    if (type == "reactiontime") {
      helperframe2 <- NewFrame %>%
        group_by(day, hour) %>%
        summarise("Median Reply time" = median(RepliedToAfter, na.rm = TRUE), .groups = "drop")
    }

    helperframe2$day <- heatmap_weekday(helperframe2$day)

    if (type == "reactiontime") {
      title_string <- "Reaction time by weekday and hour"
    } else {
      title_string <- "Reply time by weekday and hour"
    }

    # plotting Heatmap
    out <- ggplot(helperframe2, aes(hour, day)) +
      geom_tile(aes(fill = `Median Reply time`), colour = "white", linewidth = 0.2, width = 1) +
      labs(title = title_string, subtitle = time_label,
           x = paste0("Hour (", tz, ")"), y = NULL) +
      scale_fill_viridis_c(name = "Median (minutes)", option = "D", na.value = "transparent") +
      scale_y_discrete(drop = FALSE, expand = expansion(add = 0.5)) +
      coord_fixed() +
      plot_theme +
      theme(axis.ticks.x = element_blank(), legend.position = "bottom",
            legend.key.width = unit(2, "cm"), panel.grid = element_blank()) +
      scale_x_continuous(breaks = seq(0, 22, by = 2),
                         limits = c(-0.5, 23.5), expand = expansion(mult = 0),
                         labels = sprintf("%02d:00", seq(0, 22, by = 2)))
  }

  # printing output
  print(out)

  # returning data
  if (return_data == TRUE) {
    if (plot == "dist" | plot == "box") {

      return(as.data.frame(Sessionframe))
    } else {

      return(as.data.frame(helperframe2))
    }
  } else {
    return(out)
  }
}
