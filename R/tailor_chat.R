#' @title Restricting chat logs to certain authors or timeframes
#' @description Excluding parts of the chat by senders or timestamps
#' @param data A 'WhatsApp' chat log that was parsed with \code{\link[WhatsR]{parse_chat}}.
#' @param names Senders to include. The default \code{"all"} includes everyone.
#'   Plots and statistics based on the result treat excluded senders as if they
#'   had never participated. Removing a sender can make previously separated
#'   messages consecutive, changing reply times and inferred reply networks.
#' @param starttime Inclusive start in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param endtime Inclusive end in the analysis time zone. Use \code{YYYY-MM-DD} (midnight) or \code{YYYY-MM-DD HH:MM}.
#' @param exclude_sm If TRUE, excludes the WhatsApp System Messages from the descriptive statistics. Default is FALSE.
#' @param tz Time zone for this call, including any date filters. By default
#'   use the chat's \code{tz} attribute, then the time zone of \code{DateTime},
#'   then UTC. Choose a name from \code{OlsonNames()} to compare chats in one zone.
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
                        exclude_sm = FALSE,
                        tz = NULL) {
  tz <- chat_time_zone(data, tz)

  filter_chat_rows(data, names, chat_bounds(starttime, endtime, tz), exclude_sm)
}

is_chat_system_message <- function(data) {
  sender <- if ("Sender" %in% names(data)) data$Sender else data$Anonymous
  system_sender <- if (is.null(sender)) rep(FALSE, nrow(data)) else
    sender %in% "WhatsApp System Message"
  if ("SystemMessage" %in% names(data)) system_sender <- system_sender | !is.na(data$SystemMessage)
  system_sender
}

chat_time_zone <- function(data, tz = NULL) {
  if (is.null(tz)) tz <- attr(data, "tz", exact = TRUE)
  if (is.null(tz) && is.data.frame(data)) {
    times <- if ("DateTime" %in% names(data)) data[["DateTime"]] else data[["Timestamp"]]
    tz <- attr(times, "tzone", exact = TRUE)[1L]
    if (identical(tz, "")) tz <- NULL
  }
  if (is.null(tz)) return("UTC")
  if (!is.character(tz) || length(tz) != 1L || !tz %in% OlsonNames()) {
    stop("'tz' must be a single time zone from OlsonNames().", call. = FALSE)
  }
  tz
}

# Change how POSIXct instants print and how ggplot labels them, never their values.
chat_display_times <- function(data, tz) {
  if (is.data.frame(data) && inherits(data[["DateTime"]], "POSIXct") &&
      !identical(attr(data$DateTime, "tzone"), tz)) {
    attr(data$DateTime, "tzone") <- tz
  }
  data
}

chat_period_label <- function(start, end, tz) {
  paste(format(start, "%Y-%m-%d %H:%M", tz = tz), "to",
        format(end, "%Y-%m-%d %H:%M", tz = tz), tz)
}

chat_bounds <- function(starttime, endtime, tz) {
  parse_bound <- function(value, argument) {
    if (is.character(value) && length(value) == 1L && !is.na(value)) {
      if (nchar(value) == 10L) value <- paste(value, "00:00")
      # Check the whole clock string before applying the chat's DST rules.
      fmt <- "%Y-%m-%d %H:%M"
      clock <- as.POSIXct(value, format = fmt, tz = "UTC")
      if (!is.na(clock) && format(clock, fmt, tz = "UTC") == value) {
        parsed <- lubridate::force_tz(clock, tz, roll_dst = c("NA", "post"))
        if (!is.na(parsed)) return(parsed)
      }
    }
    stop(sprintf("'%s' must be a valid date or time in %s. Use YYYY-MM-DD or YYYY-MM-DD HH:MM.",
                 argument, tz), call. = FALSE)
  }

  start <- parse_bound(starttime, "starttime")
  end <- parse_bound(endtime, "endtime")
  if (start >= end) stop("'starttime' must be before 'endtime'.", call. = FALSE)
  c(start, end)
}

# A donation can omit any column. Check exact names before R can partially
# match a missing column such as Sender to Sender_anon.
require_chat_columns <- function(data, required) {
  if (!is.data.frame(data)) stop("'data' must be a data frame.", call. = FALSE)
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop("Missing required columns: ", paste(missing, collapse = ", "), ".", call. = FALSE)
  }
}

filter_chat_rows <- function(data, names, bounds, exclude_sm) {
  require_chat_columns(data, c("DateTime", "Sender"))
  if (!is.logical(exclude_sm) || length(exclude_sm) != 1L || is.na(exclude_sm)) {
    stop("'exclude_sm' must be TRUE or FALSE.", call. = FALSE)
  }
  # The single value "all" selects every sender.
  if (!identical(names, "all") && any(!names %in% data$Sender)) {
    stop("'names' must be 'all' or a vector of senders in the chat.", call. = FALSE)
  }

  keep <- !is.na(data$DateTime) & data$DateTime >= bounds[1L] & data$DateTime <= bounds[2L]
  if (!identical(names, "all")) keep <- keep & data$Sender %in% names
  if (exclude_sm) keep <- keep & !is_chat_system_message(data)
  result <- data[keep, , drop = FALSE]
  info <- attr(data, "ambiguous_dates", exact = TRUE)
  if (!is.null(info)) attr(result, "ambiguous_dates") <- subset_ambiguous_dates(info, which(keep))
  result
}
