#' @title Visualizing media files in 'WhatsApp' chat logs if chats were exported with media files
#' @description Creates summary data frames or visualizations of sent media files or file types
#' @param data A 'WhatsApp' chatlog that was parsed with \code{\link[WhatsR]{parse_chat}} and was exported using the "with media" option.
#' @param names A vector of author names that the plots will be restricted to.
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param use_filetype Compatibility argument. Attachments are always grouped by file extension.
#'   Passing FALSE issues a warning.
#' @param min_occur The minimum number of occurrences a media (type) has to have to be included in the visualization. Default is 1.
#' @param return_data If TRUE, returns the subset data frame. Default is FALSE.
#' @param media_vec File extensions to include, or "all". Legacy filename selectors are matched by their extension.
#' @param plot The type of plot that should be returned Options include "heatmap", "cumsum", "bar" and "splitbar".
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param max_categories Compatibility alias for top. Supply at most one of these arguments.
#' @param top Positive whole number of categories to show in the splitbar, ranked by total occurrences across selected senders. The default, NULL, adds no cap. Cannot be combined with min_occur greater than 1. The returned counts include all categories when top is used.
#' @import ggplot2
#' @importFrom dplyr %>%
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom methods is
#' @export
#' @return Plots and/or the subset data frame based on author names, datetime and media (type) occurrence
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_media(data, plot = "heatmap")
#'
# Visualizing sent media files
plot_media <- function(data,
                       names = "all",
                       starttime = "1960-01-01 00:00",
                       endtime = "2200-01-01 00:00",
                       use_filetype = TRUE,
                       min_occur = 1,
                       return_data = FALSE,
                       media_vec = "all",
                       plot = "bar",
                       exclude_sm = FALSE,
                       max_categories = NULL,
                       top = NULL) {

  # First of all, we assign local variables with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  defaultW <- Dates <- Sender <- Media <- NewSender <- NewMedia <- Frequency <- day <- hour <- n <- `Number of Media files` <- ave <- total <- Var1 <- Freq.Freq <- n <- NULL

  SplitX <- NULL

  # catching bad params

  # checking data
  if (!is.data.frame(data)) {stop("'data' must be a dataframe parsed with parse_chat()")}
  if (nrow(data) == 0) stop("No messages available for media plotting.", call. = FALSE)
  if (!"Media" %in% names(data)) stop("'data' must contain a Media column.", call. = FALSE)
  sender_levels <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

  # start- and endtime are convertable to POSIXct
  if (is.character(starttime) == FALSE | is.na(as.POSIXct(starttime,tz = "UTC"))) stop("starttime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (is.character(endtime) == FALSE | is.na(as.POSIXct(endtime,tz = "UTC"))) stop("endtime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (as.POSIXct(starttime,tz = "UTC") >= as.POSIXct(endtime,tz = "UTC")) stop("starttime has to be before endtime.")

  # min_occur must be >= 1
  if (min_occur < 1) stop("Please provide a min_occur of >= 1.")

  # return_data must be bool
  if (!is.logical(return_data)) stop("return_data has to be either TRUE or FALSE.")

  if (!is.logical(use_filetype) || length(use_filetype) != 1L || is.na(use_filetype)) {
    stop("use_filetype has to be either TRUE or FALSE.", call. = FALSE)
  }
  if (!use_filetype) {
    warning("use_filetype = FALSE is deprecated; media plots always use file extensions.",
            call. = FALSE)
  }

  all_media <- identical(media_vec, "all")
  if (!all_media) {
    media_vec <- media_plot_extensions(media_vec)
    available_media <- media_plot_extensions(unlist(data$Media))
    if (anyNA(media_vec) || any(!media_vec %in% available_media)) {
      stop('media_vec must be "all" or select available media types.', call. = FALSE)
    }
  }

  # plot must be one of the the preset options
  if (any(!plot %in% c("heatmap", "cumsum", "bar", "splitbar"))) stop("The plot type has to be heatmap, cumsum, bar or splitbar.")
  top <- splitbar_top(plot, min_occur, max_categories, top)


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
  keep <- is.element(data$Sender, names) & data$DateTime >= starttime & data$DateTime <= endtime
  if (exclude_sm) keep <- keep & !is_chat_system_message(data)
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0) stop("No messages available for media plotting after filtering.", call. = FALSE)
  time_label <- paste0(format(starttime, "%Y-%m-%d %H:%M", tz = "UTC"), " to ",
                       format(endtime, "%Y-%m-%d %H:%M", tz = "UTC"), " UTC")
  plot_theme <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          panel.grid.minor = element_blank())

  # Normalize each attachment before flattening it with its message metadata.
  media_types <- lapply(data$Media, function(x) {
    types <- media_plot_extensions(x)
    types[!is.na(types)]
  })
  source_rows <- rep(seq_len(nrow(data)), lengths(media_types))
  NewFrame <- data.frame(
    NewDates = data$DateTime[source_rows],
    NewSender = data$Sender[source_rows],
    NewMedia = as.character(unlist(media_types))
  )

  # creating time data
  utc <- as.POSIXlt(NewFrame$NewDates, tz = "UTC")
  NewFrame$hour <- utc$hour
  NewFrame$year <- utc$year + 1900
  NewFrame$day <- chat_weekday(utc)

  if (!all_media) {
    NewFrame <- NewFrame[NewFrame$NewMedia %in% media_vec, , drop = FALSE]
  }

  if (dim(NewFrame)[1] == 0) {
    stop("No media available after filtering; check media_vec and the selected messages.", call. = FALSE)
  }

  if (plot == "heatmap") {
    # shaping dataframe
    helperframe2 <- NewFrame %>%
      group_by(day, hour) %>%
      summarise("Number of Media files" = n())

    helperframe2$day <- heatmap_weekday(helperframe2$day)

    # plotting Heatmap
    out <- ggplot(helperframe2, aes(hour, day)) +
      theme_minimal() +
      geom_tile(aes(fill = `Number of Media files`), colour = "white", linewidth = 0.2, width = 1) +
      labs(
        title = "Media by Weekday and Hour",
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

    # printing
    print(out)

    if (return_data == TRUE) {
      # returning
      return(as.data.frame(helperframe2))
    } else {
      return(out)
    }
  }


  if (plot == "cumsum") {
    # cumulative number of media files per sender
    NewFrame$counter <- rep(1, length(NewFrame$NewMedia))
    NewFrame$total <- ave(NewFrame$counter, NewFrame$NewSender, FUN = cumsum)

    names(NewFrame) <- c("Dates", "Sender", "Media", "hour", "year", "day", "counter", "total")

    # Each sender has an independent cumulative series.
    out <- ggplot(NewFrame, aes(x = Dates, y = total, color = Sender, group = Sender)) +
      theme_minimal() +
      geom_step(direction = "hv", linewidth = 0.8) +
      scale_color_manual(values = sender_palette) +
      labs(
        title = "Cumulative number of Media files sent",
        subtitle = time_label
      ) +
      guides(x = guide_axis(angle = 45, check.overlap = TRUE)) +
      xlab("Time") +
      ylab("Total Media files sent") +
      # theme(legend.title = element_text("Media")) +
      geom_point()

    # pinting plot
    suppressMessages(print(out))

    if (return_data == TRUE) {
      # returning
      return(as.data.frame(NewFrame))
    } else {
      return(out)
    }
  }

  if (plot == "bar") {
    counts <- sort(table(NewFrame$NewMedia))
    df <- data.frame(Media = names(counts), Frequency = as.integer(counts))
    df <- df[df$Frequency >= min_occur, , drop = FALSE]

    if (dim(df)[1] == 0) {
      stop("No media available after min_occur filtering; check media_vec and the threshold.", call. = FALSE)
    }

    # Visualizig the distribution of media file types (file types sent more than x)
    out <- ggplot(df, aes(x = stats::reorder(Media, Frequency), y = Frequency, fill = Media)) +
      plot_theme +
      geom_col(width = 0.72) +
      coord_flip() +
      labs(
        title = "Distribution of sent Media files",
        subtitle = time_label,
        x = "Media file types",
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

    ## Summarize per Sender who often each domain was sent
    SumFrame <- group_by(NewFrame, NewSender, NewMedia) %>% summarise(n = n())
    SumFrame <- SumFrame[SumFrame$n >= min_occur, ]
    if (nrow(SumFrame) == 0) stop("No media available after min_occur filtering.", call. = FALSE)

    names(SumFrame) <- c("Sender", "Media", "Frequency")

    layout <- splitbar_layout(SumFrame, "Media", "Frequency", top)
    out <- ggplot(layout$data, aes(x = SplitX, y = Frequency, fill = Media)) +
      geom_col(width = layout$width, position = "identity") +
      splitbar_sender_scale(layout) +
      plot_theme +
      labs(title = "Media files by sender", subtitle = time_label, x = "Sender",
           y = "Media files", fill = "Media type")
    print(out)

    if (return_data == TRUE) {
      # returning
      return(as.data.frame(SumFrame))
    } else {
      return(out)
    }
  }

}

media_plot_extensions <- function(x) {
  x <- trimws(as.character(x))
  # Anonymized chats already store bare extensions.
  x <- ifelse(grepl("[.]", x), sub("^.*[.]", "", x), x)
  valid <- grepl("^[A-Za-z0-9]{1,16}$", x)
  x[!valid] <- NA_character_
  tolower(x)
}
