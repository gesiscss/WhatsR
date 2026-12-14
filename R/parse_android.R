android_timestamp_pattern <- paste0(
  "(?:\\d{2}\\.\\d{2}\\.\\d{2}|\\d{1,2}/\\d{1,2}/\\d{2,4}),",
  "\\h+\\d{1,2}:\\d{2}",
  "(?:\\h*(?i:am|pm|morgens|vorm\\.|mittags|nachm\\.|abends|nachts))?\\h+-\\h"
)
android_message_boundary <- paste0("\\r?\\n\\h*(?=", android_timestamp_pattern, ")")

#' @title Parsing raw 'WhatsApp' chat logs according to Android text structure
#'
#' @description Creates a data frame from an exported 'WhatsApp' chat log containing one row per message
#' and a column for DateTime when the message was sent, name of the sender and body of the message. Only works as an intermediary function
#' called from within \code{\link[WhatsR]{parse_chat}}
#' @param chatlog A UTF-8 string containing an Android transcript. The default uses the same export rules as \code{\link[WhatsR]{parse_chat}}.
#' @param newline_indicator character string defining character for newline indicators. Default is a Unicode newline.
#' @param media_indicator character string for detecting media and file attachments.
#' @param media_omitted character string inserted by 'WhatsApp' instead of file names when not exporting media.
#' @param sent_location Regex for detecting auto generated messages for locations shared via chat.
#' @param live_location Regex for detecting auto generated messages for live locations shared via chat.
#' @param datetime_indicator Regex for detecting the DateTime indicator at the beginning of each message.
#' @param newline_replace replacement string for a newline character in parsed message. Default is " start_newline ".
#' @param media_replace replacement string for omitted media files. Default is " media_omitted ".
#' @param foursquare_loc Regex for detecting sent Locations as FourSquare Links.
#' @param date_order Order of numeric dates for the whole export. See
#'   \code{\link{parse_chat}} for automatic detection and overrides.
#' @export
#' @importFrom qdapRegex rm_default
#' @importFrom stringi stri_split_fixed stri_split_regex stri_extract_all
#' @importFrom lubridate parse_date_time
#' @return A data frame containing the timestamp, name of the sender and message body
#' @examples
#' ParsedChat <- parse_android("29.01.18, 23:33 - Alice: Hi?\n 29.01.18, 23:45 - Bob: Hi\n")

# function to further parse pre-parsed chat logs from android phones
parse_android <- function(chatlog,
                          newline_indicator = "\n",
                          media_omitted = "<media omitted>",
                          media_indicator = "(file attached)",
                          sent_location = paste0(
                            "location: (?=https:\\/\\/maps\\.google\\.com\\/",
                            "\\?q=\\d\\d.\\d{6}\\,\\d\\.\\d{6})"
                          ),
                          live_location = "^live location shared$",
                          datetime_indicator = android_message_boundary,
                          newline_replace = " start_newline ",
                          media_replace = " media_omitted ",
                          foursquare_loc = "^.*: https://foursquare.com/v/.*$",
                          date_order = "auto") {

  if (missing(datetime_indicator) && missing(media_indicator) && missing(media_omitted) &&
      missing(sent_location) && missing(live_location) && missing(foursquare_loc) &&
      missing(newline_indicator) && missing(media_replace)) {
    parsed <- parse_android_localized(chatlog, android_profile_rows(whatsapp_language_table()),
                                      "auto", match.arg(date_order, c("auto", "dmy", "mdy", "ymd")),
                                      newline_replace, classify = FALSE)
    return(parsed[, c("DateTime", "Sender", "Message", "Media", "Location")])
  }

  # Replacing string for omitted media
  chat1 <- gsub(
    pattern = media_omitted,
    chatlog,
    replacement = media_replace,
    perl = TRUE
  )

  # A line break before a message header is a separator. A single final
  # line break terminates the file and may be absent.
  chat1 <- sub("\\r?\\n\\z", "", chat1, perl = TRUE)
  messages <- unlist(stri_split_regex(chat1, pattern = datetime_indicator), use.names = FALSE)
  if (identical(datetime_indicator, android_message_boundary) &&
      any(stringi::stri_detect_regex(messages, "\\r?\\n\\h*\\z"))) {
    header <- paste0("^\\h*", android_timestamp_pattern)
    stamps <- stringi::stri_extract_first_regex(messages, header)
    payload <- stringi::stri_replace_first_regex(messages, header, "")
    quoted <- android_quoted_headers(stamps, payload)
    for (i in rev(quoted)) messages[i - 1L] <- paste(messages[i - 1L], messages[i], sep = "\n")
    if (length(quoted)) messages <- messages[-quoted]
  }
  messages <- rm_default(messages, pattern = newline_indicator, replacement = newline_replace)

  ### We cut the message to form vectors for datetime, sender and the actual message

  # Splitting
  DateSplit <- stri_split_fixed(
    str = messages,
    pattern = " - ",
    n = 2
  )

  SenderSplit <- stri_split_fixed(
    str = sapply(DateSplit, "[", 2),
    pattern = ": ",
    n = 2
  )

  # Extract DateTime and encode correctly
  DateTime <- sapply(DateSplit, function(x) {
    x[1]
  })

  # Add the german AM/PM abbreviations and replace accordingly
  # so lubridate can parse it
  if (sum(grepl("morgens|vorm.|mittags|nachm.|abends|nachts",DateTime)) > 0) {

    DateTime <- gsub("morgens|vorm.|nachts", "AM",DateTime)
    DateTime <- gsub("mittags|nachm.|abends", "PM",DateTime)

  }

  DateTime <- parse_chat_timestamps(DateTime, date_order)

  # Extract sender and encode correctly
  Sender <- sapply(SenderSplit, "[", 1)

  # Extract Message
  Message <- sapply(SenderSplit, "[", 2)

  ###### Media

  # removing indicator string for attached files
  Media <- stri_split_regex(str = Message, pattern = media_indicator, n = 2)
  Media[which(sapply(Media, length) == 1)] <- NA
  Media <- sapply(Media, "[", 1)

  # The default pattern leaves the opening parenthesis outside the match.
  if (identical(media_indicator, "(file attached)")) Media <- sub("\\($", "", Media)
  Media <- trimws(Media)

  # extract location to column
  Location <- stri_extract_all(Message, regex = paste(c(live_location, sent_location), collapse = "|"))
  Location[sapply(Location, length) == 0] <- NA
  Location <- unlist(Location)

  # Add foursquare columns
  Location_fs <- stri_extract_all(Message, regex = foursquare_loc)
  Location[!is.na(Location_fs)] <- unlist(Location_fs)[!is.na(Location_fs)]

  # binding the columns together
  Result <- cbind.data.frame(DateTime,
    Sender,
    Message,
    Media,
    Location,
    stringsAsFactors = FALSE
  )

  # returning result
  return(Result)
}
