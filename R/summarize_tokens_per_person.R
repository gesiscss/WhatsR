#' @title Token Distributions for sent messages
#' @description Summarizing the distribution of tokens for sent messages
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names A vector of author names to include in the summary.
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with\code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @export
#' @return A list of class \code{whatsr_token_summary}, displayed as compact
#'   console tables, with per-author token distributions and the first and last
#'   selected message timestamps for each author. Authors without selected
#'   messages are omitted. An empty selection returns an empty list.
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' summarize_tokens_per_person(data)

############ Function to return a summary for token count messages
summarize_tokens_per_person <- function(data,
                                        names = "all",
                                        starttime = "1960-01-01 00:00",
                                        endtime = "2200-01-01 00:00",
                                        exclude_sm = FALSE) {

  data <- filter_chat_rows(data, names, starttime, endtime, exclude_sm)
  if (!"TokCount" %in% names(data)) {
    stop("'data' must contain a TokCount column.", call. = FALSE)
  }

  senders <- unique(as.character(data$Sender[!is.na(data$Sender)]))
  if (!identical(names, "all")) senders <- intersect(as.character(names), senders)
  result <- stats::setNames(lapply(senders, function(sender) {
    messages <- data[data$Sender %in% sender, , drop = FALSE]
    list(Timespan = list(Start = min(messages$DateTime), End = max(messages$DateTime)),
         TokenStats = summary(messages$TokCount))
  }), senders)
  structure(result, class = "whatsr_token_summary")
}

#' @export
print.whatsr_token_summary <- function(x, digits = 4, ...) {
  cat("Tokens per message by sender\n")
  if (!length(x)) {
    cat("\nNo messages in the selection.\n")
    return(invisible(x))
  }

  present <- !vapply(x, is.null, logical(1))
  if (!any(present)) {
    cat("\nNo matching senders in the selection.\n")
    return(invisible(x))
  }
  rows <- x[present]

  stat <- function(key) {
    vapply(rows, function(row) as.numeric(row$TokenStats[key]), numeric(1))
  }
  missing <- stat("NA's")
  missing[is.na(missing)] <- 0
  counts <- data.frame(
    Sender = names(rows), Min = stat("Min."), Q1 = stat("1st Qu."),
    Median = stat("Median"), Mean = stat("Mean"), Q3 = stat("3rd Qu."),
    Max = stat("Max."), Missing = missing
  )
  times <- data.frame(
    Sender = names(rows),
    First = vapply(rows, function(row) format_summary_time(row$Timespan$Start), ""),
    Last = vapply(rows, function(row) format_summary_time(row$Timespan$End), "")
  )

  cat("\n")
  print(counts, row.names = FALSE, na.print = "-", digits = digits)
  cat("\nSelected messages (UTC)\n")
  print(times, row.names = FALSE)
  invisible(x)
}

#' @export
`[.whatsr_token_summary` <- function(x, i) {
  structure(NextMethod("["), class = class(x))
}
