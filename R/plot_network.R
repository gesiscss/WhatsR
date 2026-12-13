#' @title Visualizing reply and mention networks in 'WhatsApp' chat logs
#' @description Plots directed interactions between authors in chat logs.
#' @param data A 'WhatsApp' chatlog that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names A vector of author names that the visualization will be restricted to. Non-listed authors will be removed.
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param return_data If TRUE, returns counts for each directed pair, with the
#'   original names in \code{Sender} and \code{AnsweredTo}. The legacy
#'   \code{Interaction} label may be shared by multiple pairs. Mention mode
#'   returns \code{Sender}, \code{Mentioned}, and the tag count \code{n}. Default is FALSE.
#' @param collapse_sessions Whether multiple subsequent messages by the same sender should be collapsed into one row. Default is FALSE.
#' @param edgetype What type of content is displayed as an edge. Must be one of "TokCount","EmojiCount","SmilieCount","LocationCount","URLCount","MediaCount" or "n".
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param network_type "reply" counts consecutive replies. "mention" counts each
#'   individual WhatsApp tag from its author to the tagged participant.
#'   Both endpoints must be known senders in \code{names}. The date range applies to
#'   messages that contain tags. Mention networks require a chat with a
#'   \code{Mentions} column and use \code{edgetype = "n"} and
#'   \code{collapse_sessions = FALSE}.
#' @importFrom data.table .I
#' @importFrom data.table .N
#' @importFrom data.table rleid
#' @importFrom data.table :=
#' @importFrom dplyr group_by summarise %>% mutate ungroup row_number
#' @importFrom visNetwork visNetwork visEdges
#' @importFrom methods is
#' @details Click a participant to highlight their direct interactions in both directions,
#' or click an arrow to highlight that interaction and its endpoints. Click an empty
#' part of the canvas to restore the full network.
#' @export
#' @return An interactive network, or a data frame of directed pairs when \code{return_data = TRUE}.
#' @examples
#' data <- readRDS(system.file("ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_network(data)
#'
### visualizing Distribution of reply times (only possible between multiple senders and recipients: n > 2)
plot_network <- function(data,
                         names = "all",
                         starttime = "1960-01-01 00:00",
                         endtime = "2200-01-01 00:00",
                         return_data = FALSE,
                         collapse_sessions = FALSE,
                         edgetype = "n",
                         exclude_sm = FALSE,
                         network_type = c("reply", "mention")) {
  network_type <- match.arg(network_type)

  # catching bad params

  # checking data
  if (!is.data.frame(data)) {stop("'data' must be a dataframe parsed with parse_chat()")}
  if (nrow(data) == 0) stop("No messages available for network plotting.", call. = FALSE)
  sender_names <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_names), "Dark 3"), sender_names)
  if (!is.numeric(data$TimeOrder)) {stop("'TimeOrder' must be a numeric column in input dataframe")}

  # start- and endtime are convertable to POSIXct
  if (is.character(starttime) == FALSE | is.na(as.POSIXct(starttime,tz = "UTC"))) stop("starttime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (is.character(endtime) == FALSE | is.na(as.POSIXct(endtime,tz = "UTC"))) stop("endtime has to be a character string in the form of 'yyyy-mm-dd hh:mm' that can be converted by as.POSIXct().")
  if (as.POSIXct(starttime,tz = "UTC") >= as.POSIXct(endtime,tz = "UTC")) stop("starttime has to be before endtime.")

  # return_data must be bool
  if (!is.logical(return_data)) stop("return_data has to be either TRUE or FALSE.")

  # collapse_sessions must be bool
  if (!is.logical(collapse_sessions)) stop("collapse_sessions has to be either TRUE or FALSE.")

  # edge type must be one of the the preset options
  if (any(!edgetype %in% c("TokCount", "EmojiCount", "SmilieCount", "LocationCount", "URLCount", "MediaCount", "n"))) stop("The edge type has to be TokCount, EmojiCount, SmilieCount, LocationCount, URLCount, MediaCount or n.")

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("exclude_sm has to be either TRUE or FALSE.")

  if (network_type == "mention") {
    if (!is.list(data$Mentions)) {
      stop("Mention networks require a Mentions column. Reparse this export with parse_chat().", call. = FALSE)
    }
    if (collapse_sessions || edgetype != "n") {
      stop('Mention networks use collapse_sessions = FALSE and edgetype = "n".', call. = FALSE)
    }
  }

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
  data <- data[is.element(data$Sender, names) & data$DateTime >= starttime & data$DateTime <= endtime, ]
  if (nrow(data) == 0) stop("No messages available for network plotting after filtering.", call. = FALSE)

  period_label <- paste0(format(min(data$DateTime), "%Y-%m-%d %H:%M", tz = "UTC"),
                         " to ", format(max(data$DateTime), "%Y-%m-%d %H:%M", tz = "UTC"), " UTC")

  interactions <- if (network_type == "mention") {
    network_mention_counts(data, names, sender_names)
  } else {
    network_reply_counts(data, exclude_sm, collapse_sessions)
  }

  if (!nrow(interactions)) {
    if (network_type == "mention") {
      stop("No resolved mentions available in the selected messages.", call. = FALSE)
    }
    stop("No interactions available in the selected messages.", call. = FALSE)
  }



  # defining function for drawing network with parameters
  draw_network <- function(dataframe, edgewidth = edgetype) {
    metric_labels <- c(TokCount = "Tokens sent", EmojiCount = "Emoji sent",
                       SmilieCount = "Smilies sent", LocationCount = "Locations sent",
                       URLCount = "Links sent", MediaCount = "Media sent",
                       n = if (network_type == "mention") "Mentions" else "Reply interactions")
    metric <- unname(metric_labels[edgewidth])
    participants <- unique(c(dataframe$Sender, dataframe$AnsweredTo))
    nodes <- data.frame(
      id = seq_along(participants),
      title = participants,
      label = participants,
      color = unname(sender_palette[participants])
    )

    # scaling function from https://stackoverflow.com/questions/18303420/how-to-map-a-vector-to-a-different-range-in-r
    linMap <- function(x, from, to) {
      if (length(x) == 0) return(numeric(0))
      if (all(x == x[1])) return(rep(from, length(x)))
      # Shifting the vector so that min(x) == 0
      x <- x - min(x)
      # Scaling to the range of [0, 1]
      x <- x / max(x)
      # Scaling to the needed amplitude
      x <- x * (to - from)
      # Shifting to the needed level
      x + from
    }

    visible <- dataframe[[edgewidth]] > 0
    weights <- dataframe[[edgewidth]][visible]
    edges <- data.frame(
      from = match(dataframe$Sender[visible], participants),
      to = match(dataframe$AnsweredTo[visible], participants),
      width = linMap(weights, 1, 10),
      arrows = rep("to", length(weights)),
      title = if (length(weights)) paste0(metric, ": ", weights) else character()
    )

    visNetwork(nodes, edges,
      height = "800px",
      width = "100%",
      main = if (network_type == "mention") "Mention network" else "Reply network",
      submain = paste0(period_label, " | Edge width: ", tolower(metric))
    ) |>
      visNetwork::visNodes(chosen = FALSE, font = list(color = "#263238")) |>
      visEdges(
        chosen = FALSE,
        color = list(inherit = "from"),
        smooth = list(enabled = TRUE, type = "curvedCW", roundness = 0.16)
      ) |>
      visNetwork::visInteraction(selectConnectedEdges = FALSE, hover = TRUE,
                                 hoverConnectedEdges = FALSE) |>
      visNetwork::visLayout(randomSeed = 42) |>
      visNetwork::visPhysics(
        solver = "barnesHut",
        barnesHut = list(gravitationalConstant = -6500, centralGravity = 0.12,
                         springLength = 180, springConstant = 0.012,
                         damping = 0.35, avoidOverlap = 1),
        stabilization = list(iterations = 1000)
      ) |>
      htmlwidgets::onRender("function(el) {
        const network = this.network;
        const frame = el.querySelector('.vis-network');
        frame.style.boxShadow = 'inset 0 0 0 1px #b5bec7';

        const nodes = network.body.data.nodes;
        const edges = network.body.data.edges;
        let stabilized = false;
        network.once('stabilized', () => { stabilized = true; });
        network.on('click', function(selection) {
          const focusedNodes = new Set(selection.nodes);
          const focusedEdges = new Set();
          if (focusedNodes.size) {
            for (const id of network.getConnectedEdges(selection.nodes[0])) {
              focusedEdges.add(id);
              const edge = edges.get(id);
              focusedNodes.add(edge.from);
              focusedNodes.add(edge.to);
            }
          } else if (selection.edges.length) {
            const edge = edges.get(selection.edges[0]);
            focusedEdges.add(edge.id);
            focusedNodes.add(edge.from);
            focusedNodes.add(edge.to);
          }

          const reset = focusedNodes.size === 0;
          nodes.update(nodes.getIds().map(id => {
            const visible = reset || focusedNodes.has(id);
            return {id, opacity: visible ? 1 : 0.14,
                    font: {color: visible ? '#263238' : 'rgba(38, 50, 56, 0.14)'}};
          }));
          edges.update(edges.getIds().map(id => ({
            id, color: {inherit: 'from', opacity: reset || focusedEdges.has(id) ? 1 : 0.08}
          })));
          // Colour updates otherwise restart the settled layout.
          if (stabilized) network.stopSimulation();
        });
      }")
  }



  widget <- draw_network(interactions, edgewidth = edgetype)
  if (!return_data) return(widget)
  print(widget)
  if (network_type == "mention") names(interactions)[names(interactions) == "AnsweredTo"] <- "Mentioned"
  as.data.frame(interactions)
}

network_mention_counts <- function(data, participants, available_senders) {
  targets <- sub("^@", "", as.character(unlist(data$Mentions, use.names = FALSE)))
  sources <- rep(as.character(data$Sender), lengths(data$Mentions))
  people <- setdiff(as.character(participants), "WhatsApp System Message")
  edges <- data.frame(Sender = sources, AnsweredTo = targets)
  known_targets <- available_senders[unambiguous_mention_names(available_senders)]
  edges <- edges[sources %in% people & targets %in% intersect(people, known_targets), , drop = FALSE]
  dplyr::group_by_at(edges, c("Sender", "AnsweredTo")) %>% summarise(n = n(), .groups = "drop")
}

network_reply_counts <- function(data, exclude_sm, collapse_sessions) {
  # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
  mutate <- trials <- start <- streak_id <- ungroup <- `draw_network` <- `.` <- `get_streaks` <- `%v%<-` <- `lagged` <- `lag` <- NULL

  # TimeOrder stores an ordering permutation, not a chronological rank per row.
  # Sort by the timestamps themselves, keeping original order for ties.
  data <- data[order(data$DateTime, seq_len(nrow(data))), ]

  # We need to exclude the WhatsApp system messages
  if (exclude_sm == TRUE) {

    Tempframe <- data[data$Sender != "WhatsApp System Message", ]

  } else{Tempframe <- data}
  if (nrow(Tempframe) < 2) stop("No interactions available in the selected messages.", call. = FALSE)

  # function for unlisting and counting elements
  Unlist_counter <- function(x) {
    if (all(is.na(unlist(x)))) {
      x <- NA
    } else {
      x <- length(unlist(x))
    }
  }


  # collapsing messages into sessions
  if (collapse_sessions == TRUE) {
    # finding start and end postions of streaks
    streaks <- data.table(Tempframe$Sender)[, .(start = .I[1], end = .I[.N]), by = rleid(Tempframe$Sender)][, rleid := NULL][]

    # we find start and endtimes of streaks
    Starttime <- data$DateTime[streaks$start]
    Endtime <- data$DateTime[streaks$end]

    # creating new vector for time difference between sessions
    SessionDiff <- vector()

    # computing time differences for sessions
    Sessionlength <- difftime(Endtime, Starttime, units = "mins")

    # What we need now is a vector of sender names in the right order but without repetitions
    # and to put int into a new dataframe
    Sessionframe <- cbind.data.frame(
      Sender = rle(as.character(Tempframe$Sender))$values,
      Starttime = Starttime,
      Endtime = Endtime,
      MessageAmount = rle(as.character(Tempframe$Sender))$lengths,
      Duration = Sessionlength
    )

    # creating new vector for computing the timediff since the last message of another person
    Replytime <- vector()

    for (i in 1:length(Sessionframe$Starttime)) {
      if (i == 1) {
        Replytime[i] <- NA
      }

      if (i != 1) {
        Replytime[i] <- difftime(Sessionframe$Starttime[i], Sessionframe$Endtime[i - 1], units = "mins")
      }
    }

    # putting it into the new dataframe:
    Sessionframe <- cbind.data.frame(
      Sessionframe,
      Replytime
    )

    # We need to reverse the order first so we can interpret edges from A -> B as a response of A to B
    # We take the Sessionframe as a basis because it excludes the WhatsApp System Messages already and
    # accounts for sessions
    Graphframe <- Sessionframe[seq(dim(Sessionframe)[1], 1), ]

    # computing aggregate counts of tokens, smilies, emoji etc

    # source: https://www.r-bloggers.com/2020/06/detecting-streaks-in-r/
    get_streaks <- function(vec) {
      x <- data.frame(trials = vec)
      x <- x %>% mutate(lagged = dplyr::lag(trials, default = NA)) %>% # IMPORTANT: This must be dplyr::lag(), not stats::lag()
        mutate(start = (trials != lagged))
      x[1, "start"] <- TRUE
      x <- x %>% mutate(streak_id = cumsum(start))
      x <- x %>%
        group_by(streak_id) %>%
        mutate(streak = row_number()) %>%
        ungroup()
      return(x)
    }

    # computing a new frame for streaks/sessions
    streak_frame <- get_streaks(Tempframe$Sender)
    Extended_streak_lengths <- sapply(rle(as.character(Tempframe$Sender))$lengths, function(x) {
      unlist(rep(x, times = x))
    })
    Extended_streak_lengths <- unlist(Extended_streak_lengths)

    # calculating easy metrics
    Sender <- streak_frame[streak_frame$start == TRUE, ]$trials
    AnsweredTo <- network_reply_targets(Tempframe$Sender, TRUE)[streak_frame$start]
    Timestamp <- Tempframe[streak_frame$start == TRUE, ]$DateTime
    Replytime <- rev(Graphframe$Replytime)
    MessageAmount <- rev(Graphframe$MessageAmount)

    # initializing empty strings
    TokCount <- rep(NA, dim(Graphframe)[1])
    SmilieCount <- rep(NA, dim(Graphframe)[1])
    EmojiCount <- rep(NA, dim(Graphframe)[1])
    LocationCount <- rep(NA, dim(Graphframe)[1])
    MediaCount <- rep(NA, dim(Graphframe)[1])
    URLCount <- rep(NA, dim(Graphframe)[1])

    # counting in for loop
    counter <- 1

    # for loop
    for (i in which(streak_frame$start == TRUE)) {
      # aggregating over streaks/sessions

      # Smilies
      if (all(is.na(unlist(Tempframe$Smilies[i:(i + Extended_streak_lengths[i] - 1)])))) {
        SmilieCount[counter] <- NA
      } else {
        SmilieCount[counter] <- length(unlist(Tempframe$Smilies[i:(i + Extended_streak_lengths[i] - 1)])[!is.na(unlist(Tempframe$Smilies[i:(i + Extended_streak_lengths[i] - 1)]))])
      }

      # Emoji
      if (all(is.na(unlist(Tempframe$Emoji[i:(i + Extended_streak_lengths[i] - 1)])))) {
        EmojiCount[counter] <- NA
      } else {
        EmojiCount[counter] <- length(unlist(Tempframe$Emoji[i:(i + Extended_streak_lengths[i] - 1)])[!is.na(unlist(Tempframe$Emoji[i:(i + Extended_streak_lengths[i] - 1)]))])
      }

      # Locations
      if (all(is.na(unlist(Tempframe$Location[i:(i + Extended_streak_lengths[i] - 1)])))) {
        LocationCount[counter] <- NA
      } else {
        LocationCount[counter] <- length(unlist(Tempframe$Location[i:(i + Extended_streak_lengths[i] - 1)])[!is.na(unlist(Tempframe$Location[i:(i + Extended_streak_lengths[i] - 1)]))])
      }

      # Media
      if (all(is.na(unlist(Tempframe$Media[i:(i + Extended_streak_lengths[i] - 1)])))) {
        MediaCount[counter] <- NA
      } else {
        MediaCount[counter] <- length(unlist(Tempframe$Media[i:(i + Extended_streak_lengths[i] - 1)])[!is.na(unlist(Tempframe$Media[i:(i + Extended_streak_lengths[i] - 1)]))])
      }

      # URLs
      if (all(is.na(unlist(Tempframe$URL[i:(i + Extended_streak_lengths[i] - 1)])))) {
        URLCount[counter] <- NA
      } else {
        URLCount[counter] <- length(unlist(Tempframe$URL[i:(i + Extended_streak_lengths[i] - 1)])[!is.na(unlist(Tempframe$URL[i:(i + Extended_streak_lengths[i] - 1)]))])
      }

      # TokCount
      if (all(is.na(unlist(Tempframe$TokCount[i:(i + Extended_streak_lengths[i] - 1)])))) {
        TokCount[counter] <- NA
      } else {
        TokCount[counter] <- sum(unlist(Tempframe$TokCount[i:(i + Extended_streak_lengths[i] - 1)])[!is.na(unlist(Tempframe$TokCount[i:(i + Extended_streak_lengths[i] - 1)]))])
      }

      # counting up
      counter <- (counter + 1)
    }

    # combining into dataset
    NetFrame <- cbind.data.frame(
      Sender,
      AnsweredTo,
      Timestamp,
      TokCount,
      SmilieCount,
      EmojiCount,
      LocationCount,
      MediaCount,
      URLCount,
      Replytime,
      MessageAmount
    )

  } else {
    Sender <- Tempframe$Sender
    Timestamp <- Tempframe$DateTime
    AnsweredTo <- network_reply_targets(Tempframe$Sender, FALSE)
    TokCount <- Tempframe$TokCount
    SmilieCount <- sapply(Tempframe$Smilies, Unlist_counter)
    EmojiCount <- sapply(Tempframe$Emoji, Unlist_counter)
    LocationCount <- sapply(Tempframe$Location, Unlist_counter)
    MediaCount <- sapply(Tempframe$Media, Unlist_counter)
    URLCount <- sapply(Tempframe$URL, Unlist_counter)

    # combining into dataset
    NetFrame <- cbind.data.frame(Sender, AnsweredTo, Timestamp, TokCount, SmilieCount, EmojiCount, LocationCount, MediaCount, URLCount)
  }

  counter <- NULL

  # Group the original endpoints separately so names cannot collide.
  NetFrame <- NetFrame[!is.na(NetFrame$Sender) & !is.na(NetFrame$AnsweredTo), , drop = FALSE]
  NetFrame$Sender <- as.character(NetFrame$Sender)
  NetFrame$AnsweredTo <- as.character(NetFrame$AnsweredTo)
  Added_Netframe <- NetFrame %>%
    group_by(Sender, AnsweredTo) %>%
    summarise(
      TokCount = sum(TokCount, na.rm = TRUE),
      EmojiCount = sum(EmojiCount, na.rm = TRUE),
      SmilieCount = sum(SmilieCount, na.rm = TRUE),
      LocationCount = sum(LocationCount, na.rm = TRUE),
      URLCount = sum(URLCount, na.rm = TRUE),
      MediaCount = sum(MediaCount, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )

  # Preserve the existing display label and column order for older callers.
  Added_Netframe$Interaction <- paste(gsub(" ", "_", Added_Netframe$Sender),
                                      gsub(" ", "_", Added_Netframe$AnsweredTo))
  Added_Netframe <- Added_Netframe[
    order(Added_Netframe$Interaction, method = "radix"),
    c("Interaction", "TokCount", "EmojiCount", "SmilieCount", "LocationCount",
      "URLCount", "MediaCount", "n", "Sender", "AnsweredTo")
  ]

  Added_Netframe
}

# Assign the previous sender to each message, or to the entire consecutive run.
network_reply_targets <- function(sender, collapse_sessions) {
  sender <- as.character(sender)
  if (!collapse_sessions) return(c(NA_character_, utils::head(sender, -1L)))
  runs <- rle(sender)
  rep(c(NA_character_, utils::head(runs$values, -1L)), runs$lengths)
}
