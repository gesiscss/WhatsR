#' @title Visualizing reply and mention networks in 'WhatsApp' chat logs
#' @description Shows a summary or an animated timeline of directed interactions between authors.
#' @param data A 'WhatsApp' chatlog that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   WhatsR removes other senders before inferring replies in both summary
#'   and timeline mode. If Alice, Bob and Carla post in that order, excluding
#'   Bob makes Carla's message count as a reply to Alice.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param return_data If TRUE, returns counts for each directed pair, with the
#'   original names in \code{Sender} and \code{AnsweredTo}. The legacy
#'   \code{Interaction} label may be shared by multiple pairs. Mention mode
#'   returns \code{Sender}, \code{Mentioned}, and the tag count \code{n}.
#'   Timeline mode returns a list of steps, nodes, edges, and cumulative updates.
#'   Default is FALSE.
#' @param collapse_sessions In reply networks, treat consecutive messages by one sender as replies
#'   to the sender of the preceding run. In timeline mode, each contribution
#'   appears when it was sent. Default is FALSE.
#' @param edgetype Edge metric. Summary mode accepts one of "n", "TokCount", "EmojiCount",
#'   "SmilieCount", "LocationCount", "URLCount", or "MediaCount", and defaults to "n".
#'   Timeline mode accepts one or more feature counts and defaults to all six.
#'   The interaction count "n" is available in summary mode.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param network_type "reply" counts consecutive replies. "mention" counts each
#'   individual WhatsApp tag from its author to the tagged participant.
#'   Both endpoints must be known senders in \code{names}. The date range applies to
#'   messages that contain tags. Mention networks require a chat with a
#'   \code{Mentions} column and use \code{edgetype = "n"} and
#'   \code{collapse_sessions = FALSE}.
#' @param mode "summary" shows aggregated interactions for the selected period.
#'   "timeline" animates cumulative reply activity.
#' @param step Playback advances by "message" or by calendar "day" in the analysis time zone. Day playback
#'   includes quiet days. Applies in timeline mode.
#' @importFrom data.table .I
#' @importFrom data.table .N
#' @importFrom data.table rleid
#' @importFrom data.table :=
#' @importFrom dplyr group_by summarise %>% mutate ungroup row_number
#' @importFrom visNetwork visNetwork visEdges
#' @importFrom methods is
#' @details Click a participant to highlight their direct interactions in both directions,
#' or click an arrow to highlight that interaction and its endpoints. Click an empty
#' part of the canvas to restore the full network. Timeline edges show running
#' totals and briefly highlight increases as playback advances.
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
#' @export
#' @return An interactive network. With \code{return_data = TRUE}, summary mode
#'   returns a data frame of directed pairs and timeline mode returns playback data.
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' plot_network(data)
#' plot_network(data, mode = "timeline", step = "day", edgetype = "TokCount")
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
                         network_type = c("reply", "mention"),
                         mode = c("summary", "timeline"),
                         step = c("message", "day"),
                         tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)
  mode <- match.arg(mode)
  network_type <- match.arg(network_type)
  if (mode == "timeline") {
    if (network_type != "reply") {
      stop('Timeline mode requires network_type = "reply".', call. = FALSE)
    }
    if (missing(edgetype)) {
      edgetype <- base::names(network_timeline_metrics)
    } else if (is.character(edgetype) && all(edgetype %in% base::names(network_timeline_metrics))) {
      require_chat_columns(data, unname(network_metric_columns[edgetype]))
    }
    return(draw_network_timeline(data, names, starttime, endtime, match.arg(step),
                                 collapse_sessions, edgetype, exclude_sm, return_data, tz))
  }
  if (!missing(step)) stop('Use step with mode = "timeline".', call. = FALSE)

  # catching bad params

  # checking data
  require_chat_columns(data, c("DateTime", "Sender", "TimeOrder"))
  if (nrow(data) == 0) stop("No messages available for network plotting.", call. = FALSE)
  sender_names <- sort(unique(as.character(data$Sender)))
  sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_names), "Dark 3"), sender_names)
  if (!is.numeric(data$TimeOrder)) {stop("'TimeOrder' must be a numeric column in input dataframe")}

  bounds <- chat_bounds(starttime, endtime, tz)
  starttime <- max(bounds[1L], min(data$DateTime, na.rm = TRUE))
  endtime <- min(bounds[2L], max(data$DateTime, na.rm = TRUE))

  # return_data must be bool
  if (!is.logical(return_data)) stop("return_data has to be either TRUE or FALSE.")

  # collapse_sessions must be bool
  if (!is.logical(collapse_sessions)) stop("collapse_sessions has to be either TRUE or FALSE.")

  # edge type must be one of the the preset options
  if (any(!edgetype %in% c("TokCount", "EmojiCount", "SmilieCount", "LocationCount", "URLCount", "MediaCount", "n"))) stop("The edge type has to be TokCount, EmojiCount, SmilieCount, LocationCount, URLCount, MediaCount or n.")

  # exclude_sm must be bool
  if (!is.logical(exclude_sm)) stop("exclude_sm has to be either TRUE or FALSE.")

  if (network_type == "reply") {
    # The per-message calculation builds all counts. Collapsed sessions
    # also support partial data when the requested metric is available.
    metrics <- if (collapse_sessions) setdiff(edgetype, "n") else base::names(network_metric_columns)
    require_chat_columns(data, unname(network_metric_columns[metrics]))
  } else {
    if (!is.list(data[["Mentions"]])) {
      stop("Mention networks require a Mentions column. Reparse this export with parse_chat().", call. = FALSE)
    }
    if (collapse_sessions || edgetype != "n") {
      stop('Mention networks use collapse_sessions = FALSE and edgetype = "n".', call. = FALSE)
    }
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
  if (nrow(data) == 0) stop("No messages available for network plotting after filtering.", call. = FALSE)

  period_label <- chat_period_label(min(data$DateTime), max(data$DateTime), tz)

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

    # initializing empty strings
    TokCount <- rep(NA, sum(streak_frame$start))
    SmilieCount <- rep(NA, sum(streak_frame$start))
    EmojiCount <- rep(NA, sum(streak_frame$start))
    LocationCount <- rep(NA, sum(streak_frame$start))
    MediaCount <- rep(NA, sum(streak_frame$start))
    URLCount <- rep(NA, sum(streak_frame$start))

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
      URLCount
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

network_timeline_metrics <- c(
  TokCount = "Tokens", EmojiCount = "Emoji", SmilieCount = "Smileys",
  LocationCount = "Locations", URLCount = "Links", MediaCount = "Media files"
)
network_metric_columns <- c(
  TokCount = "TokCount", EmojiCount = "Emoji", SmilieCount = "Smilies",
  LocationCount = "Location", URLCount = "URL", MediaCount = "Media"
)

draw_network_timeline <- function(data, names, starttime, endtime, step,
                                  collapse_sessions, edgetype, exclude_sm, return_data, tz) {
  checkmate::assert_flag(collapse_sessions)
  checkmate::assert_flag(return_data)
  metric_labels <- network_timeline_metrics
  if (!is.character(edgetype) || !length(edgetype) || any(!edgetype %in% base::names(metric_labels))) {
    stop("'edgetype' must select one or more supported edge types.", call. = FALSE)
  }
  edgetype <- unique(edgetype)
  selected <- filter_chat_rows(data, names, chat_bounds(starttime, endtime, tz), exclude_sm)
  selected <- selected[!is.na(selected$Sender), , drop = FALSE]
  if (!nrow(selected)) stop("No messages available for the activity network.", call. = FALSE)
  selected <- selected[order(selected$DateTime, seq_len(nrow(selected))), , drop = FALSE]

  if (step == "day") {
    days <- as.Date(selected$DateTime, tz = tz)
    step_id <- as.integer(days - days[1L]) + 1L
    calendar <- seq(days[1L], utils::tail(days, 1L), by = "day")
    times <- as.POSIXct(as.character(calendar), tz = tz)
  } else {
    step_id <- seq_len(nrow(selected))
    times <- selected$DateTime
  }

  senders <- as.character(selected$Sender)
  participants <- unique(senders)
  node_id <- match(senders, participants)
  previous_id <- match(network_reply_targets(senders, collapse_sessions), participants)
  palette <- stats::setNames(grDevices::hcl.colors(length(metric_labels), "Dark 3"),
                             base::names(metric_labels))

  # Build only positive updates. The first sender (or first run) has no recipient.
  entries <- lapply(edgetype, function(metric) {
    column <- selected[[network_metric_columns[[metric]]]]
    counts <- if (is.null(column)) numeric(nrow(selected)) else if (metric == "TokCount") {
      column
    } else {
      vapply(column, function(x) sum(!is.na(unlist(x))), integer(1))
    }
    keep <- !is.na(previous_id) & is.finite(counts) & counts > 0
    data.frame(Step = step_id[keep], from = node_id[keep], to = previous_id[keep],
               Feature = rep(metric, sum(keep)), Increase = counts[keep])
  })
  entries <- do.call(rbind, entries)
  grouped <- if (nrow(entries)) {
    stats::aggregate(Increase ~ Step + from + to + Feature, entries, sum)
  } else entries
  edges <- unique(grouped[c("from", "to", "Feature")])
  edges$id <- seq_len(nrow(edges))
  edge_key <- function(x) paste(x$from, x$to, x$Feature, sep = ":")
  grouped$Edge <- match(edge_key(grouped), edge_key(edges))
  grouped <- grouped[order(grouped$Step, grouped$Edge), , drop = FALSE]
  grouped$Total <- if (nrow(grouped)) stats::ave(grouped$Increase, grouped$Edge, FUN = cumsum) else numeric()
  # Use the same reference for every edge, including across feature types.
  edges$maximum <- rep(max(grouped$Total, 0), nrow(edges))
  edges$label <- unname(metric_labels[edges$Feature])
  edges$color <- unname(palette[edges$Feature])
  edges$curve <- match(edges$Feature, base::names(metric_labels))
  edges$roundness <- numeric(nrow(edges))
  if (nrow(edges)) {
    pair <- interaction(edges$from, edges$to, drop = TRUE)
    edges$roundness <- stats::ave(edges$curve, pair, FUN = function(curves) {
      if (length(curves) == 1L) return(0.16)
      seq(0.08, 0.8, length.out = length(curves))[rank(curves)]
    })
  }

  radius <- if (length(participants) <= 1L) 0 else max(145, 21 * length(participants))
  angle <- if (length(participants) == 2L) c(pi, 0) else
    2 * pi * (seq_along(participants) - 1) / length(participants) - pi / 2
  sender_levels <- sort(participants)
  sender_colors <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"),
                                   sender_levels)
  nodes <- data.frame(color = unname(sender_colors[participants]), id = seq_along(participants), label = participants,
                      first = step_id[match(participants, senders)],
                      x = radius * cos(angle), y = radius * sin(angle))
  steps <- data.frame(Step = seq_along(times), DateTime = times)
  updates <- grouped[c("Step", "Edge", "Increase", "Total")]
  if (return_data) return(list(steps = steps, nodes = nodes, edges = edges, updates = updates))

  labels <- paste(format(times, if (step == "day") "%Y-%m-%d" else "%Y-%m-%d %H:%M:%S",
                         tz = tz), tz)
  shown_types <- intersect(edgetype, edges$Feature)
  visNetwork::visNetwork(nodes[nodes$first == 1L, c("id", "label", "x", "y", "color")],
                        edges[FALSE, c("id", "from", "to")], width = "100%", height = "700px",
                        main = list(text = "Reply activity over time",
                          style = paste("font: 700 1.15rem system-ui, sans-serif;",
                                        "color: #263238; text-align: left;"))) |>
    visNetwork::visNodes(chosen = FALSE, font = list(color = "#263238", face = "sans-serif")) |>
    visNetwork::visEdges(chosen = FALSE) |>
    visNetwork::visPhysics(enabled = FALSE) |>
    visNetwork::visInteraction(hover = TRUE, selectConnectedEdges = FALSE,
                               hoverConnectedEdges = FALSE) |>
    htmlwidgets::onRender(paste(readLines(system.file("js", "activity-network.js",
      package = "WhatsR"), warn = FALSE), collapse = "\n"),
      data = list(nodes = nodes, edges = edges, updates = updates, labels = labels,
                  radius = radius,
                  legend = data.frame(label = unname(metric_labels[shown_types]),
                                      color = unname(palette[shown_types]))))
}
