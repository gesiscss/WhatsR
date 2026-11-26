#' @title Plotting emoji distributions in 'WhatsApp' chat logs
#' @description Plots four different types of graphs for the emoji contained in a parsed 'WhatsApp' chat log. Returns dataframe used for plotting if desired.
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names A vector of author names that the plots will be restricted to.
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[anytime]{anytime}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[anytime]{anytime}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param min_occur Minimum number of occurrences for emoji to be included in the plots. Default is 1.
#' @param return_data If TRUE, returns the subsetted data frame used for plotting. Default is FALSE.
#' @param emoji_vec A vector of emoji that the visualizations and data will be restricted to.
#' @param plot The type of plot that should be returned. Options are "heatmap", "cumsum", "bar" and "splitbar".
#' @param emoji_size Determines the size of the emoji displayed on top of bars for "bar"; the crowded splitbar uses a compact legend instead. Default is 10.
#' @param font_family Character string for indicating font family used to plot_emoji. Fonts might need to be installed manually, see \code{\link[extrafont]{font_import}}.
#' @param exclude_sm If TRUE, excludes the 'WhatsApp' system messages from the descriptive statistics. Default is FALSE.
#' @param max_categories Maximum number of individually named emoji types in the splitbar plot. Remaining types appear as "Other"; return_data still contains every qualifying emoji. Default is 8.
#' @import ggplot2 ragg
#' @importFrom anytime anytime
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom dplyr %>%
#' @importFrom mgsub mgsub
#' @importFrom methods is
#' @importFrom utils read.csv
#' @export
#' @return Plots and/or the subset data frame based on author names, datetime and emoji occurrence
#' @examples
#' # importing data
#' data <- readRDS(system.file("ParsedWhatsAppChat.rds", package = "WhatsR"))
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
                       max_categories = 8) {


  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  Date <- Sender <- day <- hour <- `Number of Emoji` <- ave <- total <- Var1 <- Freq <- n <- emoji <- Emoji <- Glyph <-  NULL

  # catching bad params

  # checking data
  if(!is.data.frame(data)){stop("'data' must be a dataframe parsed with parse_chat()")}
  if (nrow(data) == 0) stop("No messages available for emoji plotting.", call. = FALSE)
  sender_levels <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

  # start- and endtime are convertable to POSIXct
  if (is.character(starttime) == FALSE | is.na(anytime(starttime, asUTC=TRUE,tz="UTC"))) stop("starttime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by anytime().")
  if (is.character(endtime) == FALSE | is.na(anytime(endtime, asUTC=TRUE,tz="UTC"))) stop("endtime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by anytime().")
  if (anytime(starttime, asUTC=TRUE,tz="UTC") >= anytime(endtime, asUTC=TRUE,tz="UTC")) stop("starttime has to be before endtime.")

  # min_occur needs to be 1 or bigger
  if (min_occur < 1) stop("Please provide a min_occur of >= 1.")
  if (!is.numeric(max_categories) || length(max_categories) != 1 || is.na(max_categories) ||
      !is.finite(max_categories) || max_categories < 1 || max_categories != floor(max_categories)) {
    stop("max_categories must be a positive whole number.", call. = FALSE)
  }

  # return_data must be bool
  if (!is.logical(return_data)) stop("return_data has to be either TRUE or FALSE.")

  # emoji_vec must be in data
  if (!("all" %in% emoji_vec) & any(!emoji_vec %in% unlist(data$EmojiDescriptions, use.names = FALSE))) stop("emoji_vec has to either be \"all\" or a vector of emojis to include.")

  # plot must be one of the the preset options
  if (any(!plot %in% c("heatmap", "cumsum", "bar", "splitbar"))) stop("The plot type has to be heatmap, cumsum, bar or splitbar.")

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("exclude_sm has to be either TRUE or FALSE.")

  # switching off dplyr warning
  old_summarise_inform <- getOption("dplyr.summarise.inform")
  on.exit(options(dplyr.summarise.inform = old_summarise_inform), add = TRUE)
  options(dplyr.summarise.inform = FALSE)

  # importing Emoji dictionary
  Dictionary <- read.csv(system.file("EmojiDictionary.csv", package = "WhatsR"))

  # dedpulicating dictionary
  Dictionary <- Dictionary[Dictionary$status != "minimally-qualified" & Dictionary$status != "unqualified" ,]

  # absolutely ensure deduplication
  Dictionary <- Dictionary[!duplicated(Dictionary$Desc),]

  # setting starttime
  if (as.POSIXct(starttime,tz="UTC") <= min(data$DateTime)) {
    starttime <- min(data$DateTime)
  } else {
    starttime <- as.POSIXct(starttime,tz="UTC")
  }

  # setting endtime
  if (as.POSIXct(endtime,tz="UTC") >= max(data$DateTime)) {
    endtime <- max(anytime(data$DateTime, asUTC=TRUE,tz="UTC"))
  } else {
    endtime <- as.POSIXct(endtime,tz="UTC")
  }

  # setting names argument
  if (length(names) == 1 && names == "all") {

    if (exclude_sm == TRUE) {

      # All names in the dataframe except System Messages
      names = unique(data$Sender)[unique(data$Sender) != "WhatsApp System Message"]

      # dropping empty levels
      if (is.factor(names)) {names <- droplevels(names)}


    } else {

      # including system messages
      names = unique(data$Sender)

    }

  }

  # limiting data to time and namescope
  data <- data[is.element(data$Sender,names) & data$DateTime >= starttime & data$DateTime <= endtime,]
  if (nrow(data) == 0) stop("No messages available for emoji plotting after filtering.", call. = FALSE)
  time_label <- paste0(format(starttime, "%Y-%m-%d %H:%M", tz = "UTC"), " to ",
                       format(endtime, "%Y-%m-%d %H:%M", tz = "UTC"), " UTC")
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

  NewDates <- as.POSIXct(unlist(NewDates),origin = '1970-01-01', tz="UTC")

  # pasting together
  NewFrame <- cbind.data.frame(NewDates,NewSender,NewEmoji)

  # creating time data
  NewFrame$hour <- as.POSIXlt(NewFrame$NewDates,tz = "UTC")$hour
  NewFrame$year <- as.POSIXlt(NewFrame$NewDates,tz = "UTC")$year + 1900
  NewFrame$day <- weekdays(as.POSIXlt(NewFrame$NewDates,tz = "UTC"), abbreviate = FALSE)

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

    # factor ordering
    weekdays <- rev(c("Monday","Tuesday","Wednesday","Thursday","Friday","Saturday","Sunday"))

    # translate to english for better compatibility
    helperframe2$day <- mgsub(helperframe2$day,
                              pattern = c("Sonntag","Samstag","Freitag","Donnerstag","Mittwoch","Dienstag","Montag"),
                              replacement = weekdays)

    helperframe2$day <- as.factor(helperframe2$day)

    if (sum(weekdays %in% levels(helperframe2$day)) == 7) {

      helperframe2$day <- factor(helperframe2$day, levels = weekdays)

    } else {

      helperframe2$day <- factor(helperframe2$day,c(levels(helperframe2$day),weekdays[!weekdays %in% levels(helperframe2$day)]))
      helperframe2$day <- factor(helperframe2$day, levels = weekdays)

    }

    # plotting Heatmap
    out <- ggplot(helperframe2, aes(hour, day)) +
      geom_tile(aes(fill = `Number of Emoji`), colour = "white", linewidth = 0.2, width = 1) +
      labs(title = "Emoji by weekday and hour", subtitle = time_label,
           x = "Hour (UTC)", y = NULL,
           caption = "Blank cells: no emoji in the selected data") +
      scale_fill_viridis_c(name = "Emoji", option = "D") +
      scale_y_discrete(drop = FALSE) +
      plot_theme +
      theme(axis.ticks.x = element_blank(), legend.position = "bottom",
            legend.key.width = unit(2, "cm"), panel.grid = element_blank()) +
      coord_equal() +
      scale_x_continuous(breaks = seq(0, 22, by = 2),
        limits = c(-0.5, 23.5),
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
    out <- ggplot(df, aes(x = stats::reorder(Emoji, Freq), y = Freq)) +
      geom_col(fill = "#397A88", width = 0.72) +
      geom_text(aes(label = Glyph), family = font_family, size = emoji_size,
                hjust = -0.15, show.legend = FALSE) +
      coord_flip(clip = "off") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      labs(title = "Emoji frequency", subtitle = time_label,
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

    # Adding HTML to SumFrame
    indicator <- NULL

    for (i in seq_along(SumFrame$Emoji)) {

      indicator[i] <- which(Dictionary$Desc == gsub("Emoji_","",SumFrame$Emoji[i]))

    }

    # TODO: When we have an unequal amount of bars per person, the bar width for one person can get mangled up
    # retranslating emoji to description
    SumFrame$Glyph <- sapply(gsub("Emoji_","",SumFrame$Emoji), function(x){Dictionary[x == Dictionary$Desc,]$R.native})

    # Keep the detailed return_data; only the crowded display is condensed.
    totals <- stats::aggregate(n ~ Emoji, SumFrame, sum)
    top <- as.character(totals$Emoji[order(-totals$n, as.character(totals$Emoji))])
    top <- top[seq_len(min(length(top), max_categories))]
    other_count <- nrow(totals) - length(top)
    PlotFrame <- data.frame(Sender = as.character(SumFrame$Sender),
      Emoji = ifelse(as.character(SumFrame$Emoji) %in% top, as.character(SumFrame$Emoji), "Other"),
      n = SumFrame$n, stringsAsFactors = FALSE)
    PlotFrame <- stats::aggregate(n ~ Sender + Emoji, PlotFrame, sum)
    PlotFrame$Emoji <- factor(PlotFrame$Emoji, levels = c(top, if (other_count > 0) "Other"))
    glyph <- as.character(SumFrame$Glyph[match(top, as.character(SumFrame$Emoji))])
    descriptions <- gsub("_", " ", top)
    descriptions <- ifelse(nchar(descriptions) > 32,
                           paste0(substr(descriptions, 1, 29), "..."), descriptions)
    legend_labels <- c(paste(glyph, descriptions),
                       if (other_count > 0) sprintf("Other (%d types)", other_count))
    palette <- stats::setNames(grDevices::hcl.colors(length(top), "Dark 3"), top)
    if (other_count > 0) palette <- c(palette, Other = "#C8CDD0")
    caption <- if (other_count > 0) {
      sprintf("Top %d emoji types; Other combines %d types. Full counts: return_data=TRUE.",
              length(top), other_count)
    } else "All qualifying emoji types shown."

    out <- ggplot(PlotFrame, aes(x = Sender, y = n, fill = Emoji)) +
      geom_col(width = 0.72) +
      coord_flip() +
      scale_fill_manual(name = "Emoji", values = palette,
                        breaks = levels(PlotFrame$Emoji), labels = legend_labels) +
      labs(title = "Emoji by sender", subtitle = time_label,
           x = NULL, y = "Occurrences", caption = caption) +
      plot_theme +
      guides(fill = guide_legend(ncol = 2, byrow = TRUE)) +
      theme(panel.grid.major.y = element_blank(), legend.position = "bottom")



    # return data
    if (return_data == TRUE) {

      # returning
      return(as.data.frame(SumFrame))

    } else{return(out)}

  }

}
