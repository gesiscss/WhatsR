#' @title Visualize smilies used in 'WhatsApp' chat logs
#' @description Plots the smilies used in 'WhatsApp' chat logs by sender
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   WhatsR calculates the results as if excluded senders had never participated.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param min_occur The minimum number of occurrences a smiley has to have to be included in the visualization. Default is 1.
#' @param return_data If TRUE, returns a data frame of smilies extracted from the chat for more elaborate plotting. Default is FALSE.
#' @param smilie_vec A vector of smilies that the visualizations will be restricted to.
#' @param plot The type of plot that should be returned. Options are "heatmap", "cumsum", "bar" and "splitbar".
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the data. Default is FALSE.
#' @param max_categories Compatibility alias for top. Supply at most one of these arguments.
#' @param top Positive whole number of categories to show in the splitbar, ranked by total occurrences across selected senders. The default, NULL, adds no cap. Cannot be combined with min_occur greater than 1. The returned counts include all categories when top is used.
#' @import ggplot2
#' @importFrom methods is
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
#' @export
#' @return Plots for distribution of smilies in 'WhatsApp' chats
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_smilies(data)

# Visualizing sent smilies
plot_smilies <- function(data,
                         names = "all",
                         starttime = "1960-01-01 00:00",
                         endtime = "2200-01-01 00:00",
                         min_occur = 1,
                         return_data = FALSE,
                         smilie_vec = "all",
                         plot = "bar",
                         exclude_sm = FALSE,
                         max_categories = NULL,
                         top = NULL,
                         tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)

  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  day <- hour <- n <- `Number of Smilies` <- ave <- total <- Var1 <- Freq <- n <- DateTime <- Total <- Sender <- Smilies <- Amount <- NULL

  SplitX <- NULL

  # catching bad params

  # checking data
  require_chat_columns(data, c("DateTime", "Sender", "Smilies"))
  if (nrow(data) == 0) stop("No messages available for smiley plotting.", call. = FALSE)
  sender_levels <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

  bounds <- chat_bounds(starttime, endtime, tz)
  starttime <- max(bounds[1L], min(data$DateTime, na.rm = TRUE))
  endtime <- min(bounds[2L], max(data$DateTime, na.rm = TRUE))

  # min_occur must be >= 1
  if (min_occur < 1) stop("Please provide a 'min_occur' of >= 1.")

  # return_data must be bool
  if (!is.logical(return_data)) stop("'return_data' has to be either TRUE or FALSE.")

  # smilie_vec must be in data
  if (!("all" %in% smilie_vec) & any(!smilie_vec %in% unlist(data$Smilies, use.names = FALSE))) stop("smilie_vec has to either be \"all\" or a vector of smilies to include.")

  # plot must be one of the the preset options
  if (any(!plot %in% c("heatmap", "cumsum", "bar", "splitbar"))) stop("The plot type has to be heatmap, cumsum, bar or splitbar.")
  top <- splitbar_top(plot, min_occur, max_categories, top)


  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("'exclude_sm' has to be either TRUE or FALSE.")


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
  if (nrow(data) == 0) stop("No messages available for smiley plotting after filtering.", call. = FALSE)
  time_label <- chat_period_label(starttime, endtime, tz)
  plot_theme <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          panel.grid.minor = element_blank())

  # This tells us if at least one link is present (if it's TRUE then there's at least one smiley)
  SmiliesPresent <- !sapply(sapply(data$Smilies, is.na), sum)

  # This tells us how many elements are in each list element (includes NA aswell)
  NoElements <- lengths(data$Smilies)

  # We take the new counter and set it to zero where-ever no smilies are present
  NoElements[SmiliesPresent == FALSE] <- 0

  # Smilies
  UnlistedSmilies <- unlist(data$Smilies)
  NewSmilies <- UnlistedSmilies[!is.na(UnlistedSmilies)]

  # Senders
  NewSender <- list()

  for (i in seq_along(data$Sender)) {
    NewSender[[i]] <- rep(data$Sender[i], NoElements[i])
  }

  NewSender <- unlist(NewSender)

  # new dates
  NewDates <- list()

  for (i in seq_along(data$DateTime)) {
    NewDates[[i]] <- rep(data$DateTime[i], NoElements[i])
  }

  NewDates <- as.POSIXct(unlist(NewDates), origin = "1970-01-01",tz = tz)

  # pasting together
  NewFrame <- cbind.data.frame(NewDates, NewSender, NewSmilies)

  # creating time data
  local_time <- as.POSIXlt(NewFrame$NewDates, tz = tz)
  NewFrame$hour <- local_time$hour
  NewFrame$year <- local_time$year + 1900
  NewFrame$day <- chat_weekday(local_time)

  # setting correct smilie_vec
  if (length(smilie_vec) == 1 && smilie_vec == "all") {
    smilie_vec <- unique(NewSmilies)
  }

  # restricting to smilie_vec range
  NewFrame <- NewFrame[is.element(NewFrame$NewSmilies, smilie_vec), ]

  if (dim(NewFrame)[1] == 0) {
    stop("No smilies available after filtering; check smilie_vec and the selected messages.", call. = FALSE)
  }

  if (plot == "heatmap") {
    # shaping dataframe
    helperframe2 <- NewFrame %>%
      group_by(day, hour) %>%
      summarise("Number of Smilies" = n())

    helperframe2$day <- heatmap_weekday(helperframe2$day)

    # plotting Heatmap
    out <- ggplot(helperframe2, aes(hour, day)) +
      theme_minimal() +
      geom_tile(aes(fill = `Number of Smilies`), colour = "white", linewidth = 0.2, width=1) +
      labs(
        title = "Smilies by Weekday and Hour",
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


    if (return_data == TRUE) {
      # returning
      return(as.data.frame(helperframe2))
    } else {
      return(out)
    }
  }


  if (plot == "cumsum") {
    # Running totals must follow chronological messages, not input order.
    NewFrame <- NewFrame[order(NewFrame$NewDates, seq_len(nrow(NewFrame))), , drop = FALSE]
    NewFrame$counter <- rep(1, length(NewFrame$NewSmilies))
    NewFrame$total <- ave(NewFrame$counter, NewFrame$NewSender, FUN = cumsum)

    # setting names in dataframe
    names(NewFrame) <- c("DateTime", "Sender", "Smilies", "Hour", "Year", "Day", "Counter", "Total")

    # constructing graph
    out <- ggplot(NewFrame, aes(x = DateTime, y = Total, color = Sender)) +
      theme_minimal() +
      geom_step(direction = "hv", linewidth = 0.8) +
      scale_color_manual(values = sender_palette) +
      geom_point() +
      labs(
        title = "Cumulative number of Smilies sent",
        subtitle = time_label
      ) +
      guides(x = guide_axis(angle = 45, check.overlap = TRUE)) +
      xlab("Time") +
      ylab("Total Smilies Sent") +
      labs(color = "Sender")

    # printing plot
    print(out)

    if (return_data == TRUE) {
      # returning
      return(as.data.frame(NewFrame))
    } else {
      return(out)
    }
  }

  if (plot == "bar") {
    # Converting to dataframe to make it usable by ggplot
    df <- as.data.frame(table(NewFrame$NewSmilies))
    df <- df[order(-df$Freq), , drop = FALSE]

    # setting names in dataframe
    names(df) <- c("Smilies", "Freq")
    df <- df[df$Freq >= min_occur, , drop = FALSE]
    if (nrow(df) == 0) stop("No smilies available after min_occur filtering.", call. = FALSE)

    # Visualizig the distribution of smilies
    out <- ggplot(df, aes(x = stats::reorder(Smilies, Freq), y = Freq, fill = Smilies)) +
      plot_theme +
      geom_col(width = 0.72) +
      coord_flip() +
      labs(
        title = "Distribution of sent Smilies",
        subtitle = time_label,
        x = "Smilies",
        y = "Frequency"
      ) +
      theme(panel.grid.major.y = element_blank(), legend.position = "none")

    # printing
    print(out)

    # return data
    if (return_data == TRUE) {
      # returning
      return(as.data.frame(df))
    } else {
      return(out)
    }
  }

  if (plot == "splitbar") {
    ## Summarize per Sender how often each smiley was sent
    SumFrame <- group_by(NewFrame, NewSender, NewSmilies) %>% summarise(n = n())
    SumFrame <- SumFrame[SumFrame$n >= min_occur, ]
    if (nrow(SumFrame) == 0) stop("No smilies available after min_occur filtering.", call. = FALSE)

    # setting names in dataframe
    names(SumFrame) <- c("Sender", "Smilies", "Amount")

    layout <- splitbar_layout(SumFrame, "Smilies", "Amount", top)
    out <- ggplot(layout$data, aes(x = SplitX, y = Amount, fill = Smilies)) +
      geom_col(width = layout$width, position = "identity") +
      splitbar_sender_scale(layout) +
      plot_theme +
      labs(title = "Smilies by sender", subtitle = time_label, x = "Sender",
           y = "Smilies", fill = "Smiley")
    print(out)

    if (return_data == TRUE) {
      # returning
      return(as.data.frame(SumFrame))
    } else {
      return(out)
    }
  }
}
