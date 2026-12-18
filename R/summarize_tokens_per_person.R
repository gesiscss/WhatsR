#' @title Token Distributions for sent messages
#' @description Summarizing the distribution of tokens for sent messages
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   WhatsR calculates the results as if excluded senders had never participated.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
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
                                        exclude_sm = FALSE,
                                        tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)

  data <- filter_chat_rows(data, names, chat_bounds(starttime, endtime, tz), exclude_sm)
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
  cat("\nSelected messages (", attr(rows[[1L]]$Timespan$Start, "tzone"), ")\n", sep = "")
  print(times, row.names = FALSE)
  invisible(x)
}

#' @export
`[.whatsr_token_summary` <- function(x, i) {
  structure(NextMethod("["), class = class(x))
}
