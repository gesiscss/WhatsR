#' @title Restricting chat logs to certain authors or timeframes.
#' @description Excluding parts of the chat by senders or timestamps
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names A vector of names that the output is restricted to. Messages from other non-contained authors are excluded.
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @export
#' @return A data frame restricted to the specified timeframe and authors. Rows
#'   with missing timestamps are omitted. Original column values are preserved,
#'   including \code{TimeOrder} and \code{DisplayOrder}. Use
#'   \code{order(result$DateTime)} to get chronological row positions in the subset.
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' head(tailor_chat(data, names = "Sierra Tajon")[c("DateTime", "Sender", "TokCount")])

# Function to tailor dataframe with respect to time and author names
tailor_chat <- function(data,
                        names = "all",
                        starttime = "1960-01-01 00:00",
                        endtime = "2200-01-01 00:00",
                        exclude_sm = FALSE) {

  filter_chat_rows(data, names, starttime, endtime, exclude_sm)
}

is_chat_system_message <- function(data) {
  sender <- if ("Sender" %in% names(data)) data$Sender else data$Anonymous
  system_sender <- if (is.null(sender)) rep(FALSE, nrow(data)) else
    sender %in% "WhatsApp System Message"
  if ("SystemMessage" %in% names(data)) system_sender <- system_sender | !is.na(data$SystemMessage)
  system_sender
}

filter_chat_rows <- function(data, names, starttime, endtime, exclude_sm) {
  if (!is.data.frame(data) || !all(c("Sender", "DateTime") %in% names(data))) {
    stop("'data' must be a parsed chat with Sender and DateTime columns.", call. = FALSE)
  }
  if (!is.logical(exclude_sm) || length(exclude_sm) != 1L || is.na(exclude_sm)) {
    stop("'exclude_sm' must be TRUE or FALSE.", call. = FALSE)
  }

  parse_bound <- function(value, argument) {
    if (is.character(value) && length(value) == 1L && !is.na(value)) {
      parsed <- tryCatch(as.POSIXct(value, tz = "UTC"), error = function(e) NA)
      if (!is.na(parsed)) return(parsed)
    }
    stop(sprintf("'%s' must be a valid UTC date-time string.", argument), call. = FALSE)
  }

  start <- parse_bound(starttime, "starttime")
  end <- parse_bound(endtime, "endtime")
  if (start >= end) stop("'starttime' must be before 'endtime'.", call. = FALSE)

  # The single value "all" selects every sender.
  if (!identical(names, "all") && any(!names %in% data$Sender)) {
    stop("'names' must be 'all' or a vector of senders in the chat.", call. = FALSE)
  }

  keep <- !is.na(data$DateTime) & data$DateTime >= start & data$DateTime <= end
  if (!identical(names, "all")) keep <- keep & data$Sender %in% names
  if (exclude_sm) keep <- keep & !is_chat_system_message(data)
  data[keep, , drop = FALSE]
}
