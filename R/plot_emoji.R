#' @title Plotting emoji distributions in 'WhatsApp' chat logs
#' @description Plots four different types of graphs for the emoji contained in a parsed 'WhatsApp' chat log. Returns dataframe used for plotting if desired.
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   WhatsR calculates the results as if excluded senders had never participated.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param min_occur Minimum number of occurrences for emoji to be included in the plots. Default is 1.
#' @param return_data If TRUE, returns the subsetted data frame used for plotting. Default is FALSE.
#' @param emoji_vec A vector of emoji that the visualizations and data will be restricted to.
#' @param plot The type of plot that should be returned. Options are "heatmap", "cumsum", "bar" and "splitbar".
#' @param emoji_size Maximum glyph size for the "bar" and "splitbar" plots in millimetres. Glyphs shrink to fit the available space. Default is 10.
#' @param font_family Character string for indicating font family used to plot_emoji. Select a font installed on the current system.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param max_categories Compatibility alias for top. Supply at most one of these arguments.
#' @param top Positive whole number of categories to show in the splitbar, ranked by total occurrences across selected senders. The default, NULL, adds no cap. Cannot be combined with min_occur greater than 1. The returned counts include all categories when top is used.
#' @import ggplot2
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom dplyr %>%
#' @importFrom methods is
#' @importFrom utils read.csv
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
#' @export
#' @return Plots and/or the subset data frame based on author names, datetime and emoji occurrence
#' @examples
#' # importing data
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#'
#' # opening AGG graphics device from the ragg package (replace tempfile with filepath)
#' ragg::agg_png(tempfile(), width = 800, height = 600, res = 150)
#'
#' # plotting emoji
#' plot_emoji(data,font_family="Times", exclude_sm = TRUE) #font_family = "Noto Color Emoji" on Linux
#'
#' # Close the AGG device
#' dev.off()

# Visualizing sent emoji
plot_emoji <- function(data,
                       names = "all",
                       starttime = "1960-01-01 00:00",
                       endtime = "2200-01-01 00:00",
                       min_occur = 1,
                       return_data = FALSE,
                       emoji_vec = "all",
                       plot = "bar",
                       emoji_size = 10,
                       font_family = "Noto Color Emoji",
                       exclude_sm = FALSE,
                       max_categories = NULL,
                       top = NULL,
                       tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)


  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  Date <- Sender <- day <- hour <- `Number of Emoji` <- ave <- total <- Var1 <- Freq <- n <- emoji <- Emoji <- Glyph <-  NULL

  SplitX <- NULL

  # catching bad params

  # checking data
  require_chat_columns(data, c("DateTime", "Sender", "Emoji", "EmojiDescriptions"))
  if (nrow(data) == 0) stop("No messages available for emoji plotting.", call. = FALSE)
  sender_levels <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

  # min_occur needs to be 1 or bigger
  if (min_occur < 1) stop("Please provide a min_occur of >= 1.")

  # return_data must be bool
  if (!is.logical(return_data)) stop("return_data has to be either TRUE or FALSE.")

  # emoji_vec must be in data
  if (!("all" %in% emoji_vec) & any(!emoji_vec %in% unlist(data$EmojiDescriptions, use.names = FALSE))) stop("emoji_vec has to either be \"all\" or a vector of emojis to include.")

  # plot must be one of the the preset options
  if (any(!plot %in% c("heatmap", "cumsum", "bar", "splitbar"))) stop("The plot type has to be heatmap, cumsum, bar or splitbar.")
  top <- splitbar_top(plot, min_occur, max_categories, top)

  chat_dates <- data$DateTime
  bounds <- chat_bounds(starttime, endtime, tz)
  data <- filter_chat_rows(data, names, bounds, exclude_sm)
  if (!nrow(data)) stop("No messages available for emoji plotting after filtering.", call. = FALSE)
  chat_range <- range(as.POSIXct(chat_dates), na.rm = TRUE)
  attr(chat_range, "tzone") <- tz
  starttime <- max(chat_range[1L], bounds[1L])
  endtime <- min(chat_range[2L], bounds[2L])

  # switching off dplyr warning
  old_summarise_inform <- getOption("dplyr.summarise.inform")
  on.exit(options(dplyr.summarise.inform = old_summarise_inform), add = TRUE)
  options(dplyr.summarise.inform = FALSE)

  # importing Emoji dictionary
  Dictionary <- read.csv(system.file("extdata", "parser", "EmojiDictionary.csv", package = "WhatsR"))

  # dedpulicating dictionary
  Dictionary <- Dictionary[Dictionary$status != "minimally-qualified" & Dictionary$status != "unqualified" ,]

  # absolutely ensure deduplication
  Dictionary <- Dictionary[!duplicated(Dictionary$Desc),]

  time_label <- chat_period_label(starttime, endtime, tz)
  plot_theme <- theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"),
          panel.grid.minor = element_blank())

  # This tells us if at least one emoji is present (if TRUE then there's at least one emoji)
  EmojiPresent <- !sapply(sapply(data$Emoji, is.na),sum)

  # This tells us how many elements are in each list element (includes NA as well)
  NoElements <- lengths(data$Emoji)

  # We take the new counter and set it to zero where-ever no emoji are present
  NoElements[EmojiPresent == FALSE] <- 0

  # Emoji
  UnlistedEmojiDescriptions <- unlist(data$EmojiDescriptions)
  NewEmoji <- UnlistedEmojiDescriptions[!is.na(UnlistedEmojiDescriptions)]

  # Senders
  NewSender <- list()

  for (i in seq_along(data$Sender)) {

    NewSender[[i]] <- rep(data$Sender[i],NoElements[i])

  }

  NewSender <- unlist(NewSender)

  # New Dates
  NewDates <- list()

  for (i in seq_along(data$DateTime)) {

    NewDates[[i]] <- rep(data$DateTime[i],NoElements[i])

  }

  NewDates <- as.POSIXct(unlist(NewDates),origin = '1970-01-01', tz = tz)

  # pasting together
  NewFrame <- cbind.data.frame(NewDates,NewSender,NewEmoji)

  # creating time data
  local_time <- as.POSIXlt(NewFrame$NewDates, tz = tz)
  NewFrame$hour <- local_time$hour
  NewFrame$year <- local_time$year + 1900
  NewFrame$day <- chat_weekday(local_time)

  # setting correct emoji_vec
  if (length(emoji_vec) == 1 && emoji_vec == "all") {

    emoji_vec <- unique(NewEmoji)

  }

  # restricting to emoji_vec range
  NewFrame <- NewFrame[is.element(NewFrame$NewEmoji,emoji_vec),]

  if (dim(NewFrame)[1] == 0) {
    stop("No emoji available after filtering; check emoji_vec and the selected messages.", call. = FALSE)
  }


  if (plot == "heatmap") {

    # shaping dataframe
    helperframe2 <- NewFrame %>%
      group_by(day, hour) %>%
      summarise("Number of Emoji" = n())

    helperframe2$day <- heatmap_weekday(helperframe2$day)

    # plotting Heatmap
    out <- ggplot(helperframe2, aes(hour, day)) +
      geom_tile(aes(fill = `Number of Emoji`), colour = "white", linewidth = 0.2, width = 1) +
      labs(title = "Emoji by weekday and hour", subtitle = time_label,
           x = paste0("Hour (", tz, ")"), y = NULL) +
      scale_fill_viridis_c(name = "Emoji", option = "D") +
      scale_y_discrete(drop = FALSE, expand = expansion(add = 0.5)) +
      coord_fixed() +
      plot_theme +
      theme(axis.ticks.x = element_blank(), legend.position = "bottom",
            legend.key.width = unit(2, "cm"), panel.grid = element_blank()) +
      scale_x_continuous(breaks = seq(0, 22, by = 2),
        limits = c(-0.5, 23.5), expand = expansion(mult = 0),
        labels = sprintf("%02d:00", seq(0, 22, by = 2)))

    if (return_data == TRUE) {

      # returning
      return(as.data.frame(helperframe2))

    } else(return(out))

  }


  if (plot == "cumsum") {

    # Running totals must follow chronological message order for each sender.
    NewFrame <- NewFrame[order(NewFrame$NewDates, seq_len(nrow(NewFrame))), , drop = FALSE]
    NewFrame$counter <- rep(1,length(NewFrame$NewEmoji))
    NewFrame$total <- ave(NewFrame$counter,NewFrame$NewSender,FUN = cumsum)

    # renaming to fix plot legend
    names(NewFrame)[1:3] <- c("Date","Sender","Emoji")

    # constructing graph
    out <- ggplot(NewFrame, aes(x = Date, y = total, color = Sender)) +
      geom_step(direction = "hv", linewidth = 0.8) +
      geom_point(size = 1.6) +
      scale_color_manual(values = sender_palette) +
      labs(title = "Cumulative emoji", subtitle = time_label,
           x = NULL, y = "Emoji sent", color = "Sender") +
      plot_theme

    # pinting plot
    print(out)

    if (return_data == TRUE) {

      # returning
      return(as.data.frame(NewFrame))

    } else(return(out))

  }

  if (plot == "bar") {

    # Converting to dataframe to make it usable by ggplot
    Emoji <- names(sort(table(NewFrame$NewEmoji),decreasing = TRUE))
    Freq <- sort(table(NewFrame$NewEmoji),decreasing = TRUE)
    names(Freq) <- NULL
    df <- cbind.data.frame(Emoji = Emoji, Freq)

    # removing some random variable that comes out of nowhere
    if ("Var1" %in% colnames(df)) {

      df <- df[,-c(2)]

    }

    # restricting data frame to min_occur
    df <- df[df$Freq >= min_occur,]
    if (nrow(df) == 0) stop("No emoji available after min_occur filtering.", call. = FALSE)

    # matching emoji contained in the data with row number of dictionary
    indicator <- NULL

    for (i in df$Emoji) {

      indicator[i] <- which(Dictionary$Desc == gsub("Emoji_","",i))

    }

    # retranslating emoji to description
    df$Glyph <- sapply(gsub("Emoji_","",df$Emoji), function(x){Dictionary[x == Dictionary$Desc,]$R.native})

    # Visualizig the distribution of emoji and putting the emoji on top of the bars
    bar_time_label <- if (starttime == endtime) {
      paste(format(starttime, "%Y-%m-%d %H:%M", tz = tz), tz)
    } else {
      sub(" to ", "\n to ", time_label, fixed = TRUE)
    }
    out <- ggplot(df, aes(x = stats::reorder(Emoji, Freq), y = Freq)) +
      geom_col(fill = "#397A88", width = 0.72) +
      layer(geom = GeomWhatsREmoji, stat = "identity", position = "identity",
            mapping = aes(label = Glyph), show.legend = FALSE,
            params = list(family = font_family, size = emoji_size, hjust = 0)) +
      coord_flip() +
      scale_x_discrete(breaks = NULL) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      labs(title = "Emoji frequency", subtitle = bar_time_label,
           x = NULL, y = "Occurrences") +
      plot_theme +
      theme(panel.grid.major.y = element_blank(), legend.position = "none")

    # printing
    print(out)

    # return data
    if (return_data == TRUE) {

      # returning
      return(as.data.frame(df))

    } else{return(out)}

  }

  if ( plot == "splitbar") {

    ## Summarize per Sender how often each domain was sent
    SumFrame <-  group_by(NewFrame, NewSender, NewEmoji) %>% summarise(n = n())
    SumFrame <- SumFrame[SumFrame$n >= min_occur,]
    if (nrow(SumFrame) == 0) stop("No emoji available after min_occur filtering.", call. = FALSE)

    # renaming to fix plot legend
    names(SumFrame)[1:2] <- c("Sender","Emoji")

    SumFrame$Glyph <- Dictionary$R.native[match(gsub("Emoji_", "", SumFrame$Emoji),
                                               Dictionary$Desc)]
    layout <- splitbar_layout(SumFrame, "Emoji", "n", top)
    out <- ggplot(layout$data, aes(x = SplitX, y = n, fill = Emoji)) +
      geom_col(width = layout$width, position = "identity") +
      splitbar_sender_scale(layout) +
      plot_theme +
      layer(geom = GeomWhatsREmoji, stat = "identity", position = "identity",
            mapping = aes(label = Glyph), show.legend = FALSE,
            params = list(family = font_family, size = emoji_size, hjust = 0.5,
                          vjust = 0, slot_width = layout$width)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      theme(legend.position = "none") +
      labs(title = "Emoji by sender", subtitle = time_label, x = "Sender",
           y = "Occurrences", fill = "Emoji")
    print(out)

    if (return_data == TRUE) {

      # returning
      return(as.data.frame(SumFrame))

    } else{return(out)}

  }

}

# Fit glyphs at draw time so a resized graphics device uses its current panel size.
GeomWhatsREmoji <- ggproto("GeomWhatsREmoji", GeomText,
  parameters = function(extra = FALSE) c(GeomText$parameters(extra), "slot_width"),
  draw_panel = function(data, panel_params, coord, slot_width = NULL, ...) {
    labels <- GeomText$draw_panel(data, panel_params, coord, ...)
    if (!is.null(slot_width)) {
      slot_width <- diff(coord$transform(data.frame(x = c(1, 1 + slot_width)), panel_params)$x)
    }
    grid::gTree(children = grid::gList(labels), slot_width = slot_width,
                cl = "whatsr_emoji_labels")
  }
)

#' @importFrom grid makeContent
#' @export
makeContent.whatsr_emoji_labels <- function(x) {
  labels <- x$children[[1L]]
  if (!length(labels$label)) return(x)

  panel_height <- grid::convertHeight(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  panel_width <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  if (is.null(x$slot_width)) {
    row_height <- panel_height / (length(labels$label) + 0.2)
    gap <- min(4, row_height / 8, panel_width / 40)
    labels$x <- labels$x + grid::unit(gap, "pt")
    available <- panel_width - max(grid::convertX(labels$x, "pt", valueOnly = TRUE)) - gap
    labels$gp$fontsize <- pmin(labels$gp$fontsize, 0.7 * row_height)
  } else {
    available <- 0.88 * panel_width * x$slot_width
    gap <- min(4, available / 5)
    labels$y <- labels$y + grid::unit(gap, "pt")
    headroom <- panel_height - max(grid::convertY(labels$y, "pt", valueOnly = TRUE)) - gap
    labels$gp$fontsize <- pmin(labels$gp$fontsize, max(0, headroom))
  }
  # Measure glyphs independently of their positions to cap the font size by width.
  glyph_widths <- vapply(seq_along(labels$label), function(i) {
    glyph <- grid::textGrob(labels$label[i], gp = grid::gpar(
      fontsize = labels$gp$fontsize[i], fontfamily = labels$gp$fontfamily[i]))
    grid::convertWidth(grid::grobWidth(glyph), "pt", valueOnly = TRUE)
  }, numeric(1))
  labels$gp$fontsize <- labels$gp$fontsize * min(1, max(0, available) / max(1, glyph_widths))
  grid::setChildren(x, grid::gList(labels))
}
