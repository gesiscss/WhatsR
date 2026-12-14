#' @title Wordclouds for 'WhatsApp' chat logs
#' @description Creates a wordcloud by author for 'WhatsApp' chat logs. Requires raw message text to be present in data.
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}} and anonymize = FALSE or anonymize = "add"
#' @param names A vector of author names that the plots will be restricted to.
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param stop The language for stopword removal. Stopwords are taken from the bundled English and German lists originally obtained from the tm package. Options are "english" and "german".
#' @param comparison Must be TRUE or FALSE. If TRUE, will split up wordcloud by sender. Default is FALSE.
#' @param return_data If TRUE, returns the complete frequency table after stopword/min_occur filtering, including words omitted from the top-word display. Default is FALSE.
#' @param font_size Relative text size for the word cloud. The default of 10 fits the words to each panel. Smaller values give the layout more room between words.
#' @param remove_stops Either TRUE or FALSE, default is TRUE. Configures whether stopwords from the bundled English and German lists originally obtained from the tm package are removed from the text strings.
#' @param min_occur Sets the minimum frequency a token must occur in the chat for it to be included in the plot. Default is 5.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from word clouds. Default is FALSE.
#' @param max_words Maximum number of words shown in the single wordcloud. The complete frequency table remains available with return_data = TRUE. Default is 100.
#' @param max_words_per_sender Maximum number of words shown per sender in comparison mode. The complete frequency table remains available with return_data = TRUE. Default is 20.
#' @import ggplot2
#' @importFrom dplyr bind_rows
#' @importFrom ggwordcloud geom_text_wordcloud_area
#' @importFrom methods is
#' @export
#' @return A wordcloud plot per author for 'WhatsApp' chat logs
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_wordcloud(data, comparison = TRUE, min_occur = 6)

################## Function to make a wordcloud
plot_wordcloud <- function(data,
                           names = "all",
                           starttime = "1960-01-01 00:00",
                           endtime = "2200-01-01 00:00",
                           remove_stops = TRUE,
                           stop = "english",
                           comparison = FALSE,
                           return_data = FALSE,
                           font_size = 10,
                           min_occur = 5,
                           exclude_sm = FALSE,
                           max_words = 100,
                           max_words_per_sender = 20) {

  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  `tokens` <- `freq` <- `word` <- `sender` <- NULL

  # catching bad params

  # checking data
  if (!is.data.frame(data)) {stop("'data' must be a dataframe parsed with parse_chat()")}
  if (nrow(data) == 0) stop("No messages available for wordcloud plotting.", call. = FALSE)
  sender_levels <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

  # start- and endtime are convertable to POSIXct
  if (is.character(starttime) == FALSE | is.na(as.POSIXct(starttime,tz = "UTC"))) stop("starttime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (is.character(endtime) == FALSE | is.na(as.POSIXct(endtime,tz = "UTC"))) stop("endtime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (as.POSIXct(starttime,tz = "UTC") >= as.POSIXct(endtime,tz = "UTC")) stop("starttime has to be before endtime.")

  # font_size must be >= 1
  if (!is.numeric(font_size) || length(font_size) != 1L ||
      !is.finite(font_size) || font_size < 1) {
    stop("Please provide a finite 'font_size' of >= 1.", call. = FALSE)
  }

  # min_occur must be >= 1
  if (min_occur < 1) stop("Please provide a 'min_occur' of >= 1.")
  for (value in list(max_words = max_words, max_words_per_sender = max_words_per_sender)) {
    if (!is.numeric(value) || length(value) != 1 || is.na(value) ||
        !is.finite(value) || value < 1 || value != floor(value)) {
      stop("max_words and max_words_per_sender must be positive whole numbers.", call. = FALSE)
    }
  }

  # return_data must be bool
  if (!is.logical(return_data)) stop("'return_data' has to be either TRUE or FALSE.")

  # comparison must be bool
  if (!is.logical(comparison)) stop("'comparison' has to be either TRUE or FALSE.")

  # remove_stops must be bool
  if (!is.logical(remove_stops)) stop("'remove_stops' has to be either TRUE or FALSE.")

  # stop must be in data
  if (any(!stop %in% c("english", "german"))) stop("The language for stopword removal has to be 'english' or 'german'.")

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("'exclude_sm' has to be either TRUE or FALSE.")

  # importing tm stopwords
  tm_stopwords <- readRDS(system.file("extdata", "text", "tm_stopwords.rds", package = "WhatsR"))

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
  if (nrow(data) == 0) stop("No messages available for wordcloud plotting after filtering.", call. = FALSE)
  if (all(is.na(unlist(data$TokVec)))) stop("No words available in the selected messages.", call. = FALSE)
  time_label <- paste0(format(starttime, "%Y-%m-%d %H:%M", tz = "UTC"), " to ",
                       format(endtime, "%Y-%m-%d %H:%M", tz = "UTC"), " UTC")
  threshold_label <- paste0("Words appearing at least ", min_occur,
                            if (min_occur == 1) " time" else " times")
  cloud_theme <- theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", hjust = 0),
          plot.subtitle = element_text(colour = "grey35", hjust = 0),
          plot.caption = element_text(colour = "grey35", hjust = 0),
          plot.margin = margin(10, 12, 10, 12),
          legend.position = "none")


  # comparisons
  if (comparison == FALSE) {
    words <- data.frame(tolower(unlist(data$TokVec)[unlist(data$TokVec) != "NA"]))
    colnames(words) <- "tokens"

    # Setting Size as time of occurance
    words <- as.data.frame(table(words$tokens))
    words <- words[order(-words$Freq), ]
    colnames(words) <- c("tokens", "freq")

    # removing stopwords if desired
    if (remove_stops == TRUE) {
      # computing intersection and excluding rows
      words <- words[!(words$tokens %in% tm_stopwords[[stop]]), , drop = FALSE]
    }

    # removing everything below min_occur
    index <- which(words$freq < min_occur)
    if (length(index) != 0) {
      words <- words[-c(index), ]
    }

    if (dim(words)[1] == 0) {
      stop("No words available after stopword and min_occur filtering; try lowering min_occur.", call. = FALSE)
    }

    PlotWords <- words[order(-words$freq, as.character(words$tokens)), , drop = FALSE]
    PlotWords <- utils::head(PlotWords, max_words)
    caption <- if (nrow(PlotWords) < nrow(words)) {
      paste0(threshold_label, "; top ", nrow(PlotWords), " of ", nrow(words),
             " words shown; full frequencies: return_data=TRUE.")
    } else threshold_label
    # plotting basic wordcloud
    out <- ggplot(PlotWords, aes(label = tokens, size = freq)) +
      wordcloud_panel(font_size, colour = "#397A88") +
      scale_size_area(max_size = 10) +
      labs(title = "Words in the conversation", subtitle = time_label,
           caption = caption) +
      cloud_theme
  }

  if (comparison == TRUE) {
    # Split dataframe by sender
    words <- split(data, data$Sender)

    # function to get word frequencies per sneder
    GetWordFreq <- function(x) {
      WordFreq <- as.data.frame(table(tolower(unlist(x$TokVec)[unlist(x$TokVec) != "NA"])))

      if (dim(WordFreq)[1] != 0) {
        WordFreq <- WordFreq[order(-WordFreq$Freq), ]
        colnames(WordFreq) <- c("word", "freq")
        WordFreq$sender <- rep(unique(x$Sender), dim(WordFreq)[1])
      }

      return(WordFreq)
    }

    # Follow exclude_sm even when explicit sender names are supplied.
    FreqList <- lapply(words, GetWordFreq)
    if (exclude_sm == TRUE) FreqList["WhatsApp System Message"] <- NULL
    FreqFrame <- dplyr::bind_rows(FreqList)

    # removing stopwords if desired
    if (remove_stops == TRUE) {
      # computing intersection and excluding rows
      FreqFrame <- FreqFrame[!(FreqFrame$word %in% tm_stopwords[[stop]]), , drop = FALSE]
    }

    # removing everything below min_occur
    index <- which(FreqFrame$freq < min_occur)
    if (length(index) != 0) {
      FreqFrame <- FreqFrame[-c(index), ]
    }

    if (dim(FreqFrame)[1] == 0) {
      stop("No words available after stopword and min_occur filtering; try lowering min_occur.", call. = FALSE)
    }

    PlotFrame <- FreqFrame[order(as.character(FreqFrame$sender), -FreqFrame$freq,
                                 as.character(FreqFrame$word)), , drop = FALSE]
    rank <- stats::ave(seq_len(nrow(PlotFrame)), as.character(PlotFrame$sender), FUN = seq_along)
    PlotFrame <- PlotFrame[rank <= max_words_per_sender, , drop = FALSE]
    caption <- if (nrow(PlotFrame) < nrow(FreqFrame)) {
      paste0(threshold_label, "; top ", max_words_per_sender,
             " words per sender shown; full frequencies: return_data=TRUE.")
    } else threshold_label
    # Plotting facetted plot
    out <- ggplot(PlotFrame, aes(label = word, size = freq, colour = sender)) +
      wordcloud_panel(font_size) +
      scale_size_area(max_size = 10) +
      scale_colour_manual(values = sender_palette) +
      labs(title = "Words by sender", subtitle = time_label,
           caption = caption) +
      cloud_theme +
      theme(strip.text = element_text(face = "bold", size = 11),
            strip.background = element_rect(fill = "grey95", colour = NA),
            panel.spacing = unit(0.4, "cm")) +
      facet_wrap(~sender, ncol = min(2L, length(unique(PlotFrame$sender))))
  }

  # returning data if desired
  if (return_data == TRUE) {
    print(out)

    if (comparison == TRUE) {

      return(FreqFrame)
    } else {

      return(words)
    }
  } else {
    print(out)
    return(out)
  }
}

# Keep ggwordcloud's collision-aware packing and size the words for the panel it draws in.
wordcloud_panel <- function(font_size, ...) {
  cloud <- geom_text_wordcloud_area(..., rm_outside = TRUE, shape = "square",
                                    area_corr = FALSE, grid_margin = 2, use_richtext = FALSE)
  base_geom <- cloud$geom
  cloud$geom <- ggproto("GeomWhatsRWordcloud", base_geom,
    parameters = function(extra = FALSE) base_geom$parameters(extra),
    draw_panel = function(data, panel_params, coord, ...) {
      words <- base_geom$draw_panel(data, panel_params, coord, ...)
      grid::gTree(words = words, relative_size = font_size / 10,
                  cl = "whatsr_wordcloud_panel")
    }
  )
  cloud
}

#' @export
makeContent.whatsr_wordcloud_panel <- function(x) {
  width <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  height <- grid::convertHeight(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  words <- x$words
  if (!length(words$lab) || width <= 0 || height <= 0) return(x)

  dimensions <- vapply(seq_along(words$lab), function(i) {
    label <- grid::textGrob(words$lab[i], gp = grid::gpar(
      fontsize = words$data$size[i] * .pt, fontfamily = words$data$family[i],
      fontface = words$data$fontface[i]))
    c(grid::convertWidth(grid::grobWidth(label), "pt", valueOnly = TRUE),
      grid::convertHeight(grid::grobHeight(label), "pt", valueOnly = TRUE))
  }, numeric(2))

  # Budget space for word shapes and gaps, while keeping the longest word inside.
  text_area <- sum((dimensions[1, ] + 4) * (dimensions[2, ] + 4))
  scale <- min(x$relative_size * sqrt(0.24 * width * height / text_area),
               0.86 * width / max(1, dimensions[1, ]),
               0.36 * height / max(1, dimensions[2, ]))
  words$data$size <- words$data$size * scale
  grid::setChildren(x, grid::gList(words))
}
