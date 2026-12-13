#' Animate a WhatsApp reply network over time
#'
#' @param data A chat parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Sender names to include, or "all".
#' @param starttime,endtime Inclusive UTC date-time bounds for the selection.
#' @param step Advance by "message" or by UTC "day". Day playback includes quiet days.
#' @param collapse_sessions Attribute messages in a consecutive run by one sender
#'   to the sender of the preceding run. Each contribution appears when it was sent.
#' @param edgetype Character vector of edge types to show. Options are "TokCount",
#'   "EmojiCount", "SmilieCount", "LocationCount", "URLCount", and "MediaCount".
#'   The default includes all types.
#' @param exclude_sm Exclude WhatsApp System Messages before assigning replies.
#' @param return_data Return the playback data instead of the widget.
#' @details Each message is attributed to the sender of the preceding selected
#'   message, using input order for equal timestamps. Without session collapsing,
#'   consecutive messages by the same sender create self-loops. A message or run
#'   without a preceding sender introduces its participant without creating an edge.
#'   Edge width shows the running total on one fixed square-root scale across all feature types.
#'   Labels show running totals. Increases flash briefly as you step forward.
#'   Click a node or arrow to highlight its connections.
#' @return An interactive htmlwidget, or a list containing the timeline steps,
#'   nodes with their first visible step, edge definitions, and sparse updates with
#'   the increase and running total of each changed edge.
#' @export
plot_activity_network <- function(data,
                                  names = "all",
                                  starttime = "1960-01-01 00:00",
                                  endtime = "2200-01-01 00:00",
                                  step = c("message", "day"),
                                  collapse_sessions = FALSE,
                                  edgetype = c("TokCount", "EmojiCount", "SmilieCount",
                                               "LocationCount", "URLCount", "MediaCount"),
                                  exclude_sm = FALSE,
                                  return_data = FALSE) {
  step <- match.arg(step)
  checkmate::assert_flag(collapse_sessions)
  checkmate::assert_flag(return_data)
  metric_labels <- c(TokCount = "Tokens", EmojiCount = "Emoji", SmilieCount = "Smileys",
                     LocationCount = "Locations", URLCount = "Links", MediaCount = "Media files")
  if (!is.character(edgetype) || !length(edgetype) || any(!edgetype %in% base::names(metric_labels))) {
    stop("'edgetype' must select one or more supported edge types.", call. = FALSE)
  }
  edgetype <- unique(edgetype)
  selected <- filter_chat_rows(data, names, starttime, endtime, exclude_sm)
  selected <- selected[!is.na(selected$Sender), , drop = FALSE]
  if (!nrow(selected)) stop("No messages available for the activity network.", call. = FALSE)
  selected <- selected[order(selected$DateTime, seq_len(nrow(selected))), , drop = FALSE]

  if (step == "day") {
    days <- as.Date(selected$DateTime, tz = "UTC")
    step_id <- as.integer(days - days[1L]) + 1L
    times <- as.POSIXct(seq(days[1L], utils::tail(days, 1L), by = "day"), tz = "UTC")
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
  features <- c(EmojiCount = "Emoji", SmilieCount = "Smilies", LocationCount = "Location",
                URLCount = "URL", MediaCount = "Media")
  entries <- lapply(edgetype, function(metric) {
    column <- if (metric == "TokCount") selected$TokCount else selected[[features[[metric]]]]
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

  labels <- format(times, if (step == "day") "%Y-%m-%d UTC" else "%Y-%m-%d %H:%M:%S UTC",
                   tz = "UTC")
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
