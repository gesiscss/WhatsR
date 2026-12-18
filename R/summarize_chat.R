#' @title Basic 'WhatsApp' chat log Statistics
#' @description Creates a list of basic information about a single 'WhatsApp' chat log
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#'   If you filtered the chat with \code{\link{tailor_chat}}, the summary
#'   treats excluded senders as if they had never participated.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
#' @export
#' @return A list of class \code{whatsr_chat_summary}, with a compact console
#'   display, containing: \cr
#'
#'      1) The number of messages in the chat \cr
#'      2) The number of tokens in the chat  \cr
#'      3) The number of distinct senders, excluding WhatsApp System Messages  \cr
#'      4) The date of the first message\cr
#'      6) The date of the last message\cr
#'      7) The total duration of the chat \cr
#'      8) The number of WhatsApp System Messages in the selected rows \cr
#'      9) The number of emoji in the chat \cr
#'      10) The number of smilies in the chat \cr
#'      11) The number of links in the chat\cr
#'      12) The number of media in the chat\cr
#'      12) The number of locations in the chat\cr
#'
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' summarize_chat(data)

###### Basic statistics
summarize_chat <- function(data, exclude_sm = FALSE, tz = NULL) {
  tz <- chat_time_zone(data, tz)
  data <- chat_display_times(data, tz)

  # catching bad params

  # checking data
  if(!is.data.frame(data)){stop("'data' must be a dataframe parsed with parse_chat()")}

  # exclude_sm must be bool
  if (!is.logical(exclude_sm) || length(exclude_sm) != 1L || is.na(exclude_sm)) {
    stop("'exclude_sm' must be TRUE or FALSE.", call. = FALSE)
  }

  # getting existing column names
  vars <- colnames(data)

  # creating list object
  Basics <- as.list(rep(NA, 12))
  names(Basics) <- c(
    "NumberOfMessages",
    "NumberOfTokens",
    "NumberOfParticipants",
    "StartDate",
    "EndDate",
    "TimeSpan",
    "NumberOfSystemMessages",
    "NumberOfEmoji",
    "NumberOfSmilies",
    "NumberOfLinks",
    "NumberOfMedia",
    "NumberOfLocation"
  )

  system <- is_chat_system_message(data)
  if (exclude_sm) {
    data <- data[!system, , drop = FALSE]
    system <- system[!system]
  }

  # NumberOfMessages
  Basics$NumberOfMessages <- dim(data)[1]

  # NumberOfTokens
  if ("TokCount" %in% vars) {
    Basics$NumberOfTokens <- sum(data$TokCount,na.rm = TRUE)
  }

  sender <- if ("Sender" %in% vars) data$Sender else data$Anonymous
  if (!is.null(sender)) {
    Basics$NumberOfParticipants <- length(unique(sender[!system & !is.na(sender)]))
  }

  if ("DateTime" %in% vars) {
    dates <- data$DateTime[!is.na(data$DateTime)]
    Basics$StartDate <- if (length(dates)) min(dates) else data$DateTime[NA_integer_]
    Basics$EndDate <- if (length(dates)) max(dates) else data$DateTime[NA_integer_]
    Basics$TimeSpan <- difftime(Basics$EndDate, Basics$StartDate)
  }

  # NumberOfEmoji
  if ("Emoji" %in% vars) {
    Basics$NumberOfEmoji <- sum(!is.na(unlist(data$Emoji)))
  }

  # NumberOfSmilies
  if ("Smilies" %in% vars) {
    Basics$NumberOfSmilies <- sum(!is.na(unlist(data$Smilies)))
  }

  if (any(c("Sender", "Anonymous", "SystemMessage") %in% vars)) {
    Basics$NumberOfSystemMessages <- sum(system)
  }

  # NumberOfLinks
  if ("URL" %in% vars) {
    Basics$NumberOfLinks <- sum(!is.na(unlist(data$URL)))
  }

  # NumberOfMedia
  if ("Media" %in% vars) {
    Basics$NumberOfMedia <- sum(!is.na(unlist(data$Media)))
  }

  # NumberOfLocation
  if ("Location" %in% vars) {
    Basics$NumberOfLocation <- sum(!is.na(unlist(data$Location)))
  }

  structure(Basics, class = "whatsr_chat_summary")
}

#' @export
print.whatsr_chat_summary <- function(x, ...) {
  labels <- c("Messages", "Participants", "WhatsApp System Messages", "Tokens",
              "Emoji", "Smileys", "Links", "Media", "Locations")
  keys <- c("NumberOfMessages", "NumberOfParticipants", "NumberOfSystemMessages",
            "NumberOfTokens", "NumberOfEmoji", "NumberOfSmilies", "NumberOfLinks",
            "NumberOfMedia", "NumberOfLocation")
  counts <- unlist(x[keys], use.names = FALSE)
  count_text <- format(counts, trim = TRUE, big.mark = ",")
  count_text[is.na(counts)] <- "-"

  cat("WhatsApp chat summary\n\n")
  cat(paste(format(labels), count_text, sep = "  "), sep = "\n")
  if (!inherits(x$StartDate, "POSIXt") && is.na(x$StartDate)) return(invisible(x))
  tz <- attr(x$StartDate, "tzone")
  cat("\nPeriod (", if (is.null(tz)) "UTC" else tz, ")\n", sep = "")
  cat("First message  ", format_summary_time(x$StartDate), "\n", sep = "")
  cat("Last message   ", format_summary_time(x$EndDate), "\n", sep = "")
  duration <- if (is.na(x$TimeSpan)) "-" else format(round(x$TimeSpan, 2), trim = TRUE)
  cat("Duration       ", duration, "\n", sep = "")
  invisible(x)
}

format_summary_time <- function(time) {
  if (is.na(time)) "-" else format(time, "%Y-%m-%d %H:%M:%S")
}
