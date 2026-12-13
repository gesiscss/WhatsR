ios_timestamp_pattern <- paste0(
  "\\[(?:\\d{2}\\.\\d{2}\\.\\d{2}|",
  "\\d{1,2}/\\d{1,2}/\\d{2,4}|\\d{1,2}-\\d{1,2}-\\d{4}),",
  "\\h+\\d{1,2}:\\d{2}(?::\\d{2})?",
  "(?:\\h+(?i:am|pm|morgens|vorm\\.|mittags|nachm\\.|abends|nachts))?\\h*\\]"
)

ios_message_boundary <- paste0("\\r?\\n\\h*(?=", ios_timestamp_pattern, ")")

#' @title Parsing raw 'WhatsApp' chat log according to iOs text structure
#'
#' @description Creates a data frame from an exported 'WhatsApp' chat log containing one row per message
#' and a column for DateTime when the message was send, name of the sender and body of the message. Only works as an intermediary function
#' called from within \code{\link[WhatsR]{parse_chat}}
#' @param chatlog A UTF-8 string containing an iPhone transcript. Preserve original line
#'   endings to distinguish embedded timestamps in multiline messages. Defaults
#'   use device-derived language rules. Explicit custom delimiter or attachment
#'   patterns use the historical parser.
#' @param newline_indicator Character string defining character for newline indicators. Default is a Unicode newline.
#' @param media_indicator Character string for detecting media and file attachments.
#' @param media_omitted Character string inserted by 'WhatsApp' instead of file names when not exporting media.
#' @param sent_location Regex for detecting auto generated messages for locations shared via chat.
#' @param live_location Regex for detecting auto generated messages for locations shared via chat.
#' @param datetime_indicator Regex for detecting the DateTime indicator at the beginning of each message.
#' @param newline_replace Replacement string for a newline character in parsed message. Default is " start_newline ".
#' @param media_replace Replacement string for omitted media files. Default is " media_omitted ".
#' @param foursquare_loc Regex for detecting sent Locations as FourSquare Links.
#' @param date_order Order of numeric dates for the whole export. See
#'   \code{\link{parse_chat}} for automatic detection and overrides.
#' @export
#' @importFrom qdapRegex rm_default
#' @importFrom stringi stri_split_fixed stri_split_regex stri_extract_all
#' @importFrom lubridate parse_date_time
#' @return A data frame containing the timestamp, name of the sender and message body
#' @examples
#' ParsedChat <- parse_ios("[29.01.18, 23:33:00] Alice: Hello?\n[29.01.18, 23:45:01] Bob: Hello")

# function to further parse pre-parsed chat logs from iOs phones
parse_ios <- function(chatlog,
                      newline_indicator = "\n",
                      media_omitted = "<media omitted>",
                      media_indicator = "^<attached:\\s(.)*?\\.(.)*?>$",
                      sent_location = paste0(
                        "location: (?=https:\\/\\/maps\\.google\\.com\\/",
                        "\\?q=\\d\\d.\\d{6}\\,\\d\\.\\d{6})"
                      ),
                      live_location = "^live location shared$",
                      datetime_indicator = ios_message_boundary,
                      newline_replace = " start_newline ",
                      media_replace = " media_omitted ",
                      foursquare_loc = "^.*: https://foursquare.com/v/.*$",
                      date_order = "auto") {

  if (missing(datetime_indicator) && missing(media_indicator) && missing(media_omitted) &&
      missing(sent_location) && missing(live_location) && missing(foursquare_loc) &&
      missing(newline_indicator) && missing(media_replace) && !ios_legacy_opening(chatlog)) {
    parsed <- parse_ios_localized(chatlog, ios_profile_rows(whatsapp_language_table()),
                                  "auto", match.arg(date_order, c("auto", "dmy", "mdy", "ymd")), newline_replace, classify = FALSE)
    return(parsed[, c("DateTime", "Sender", "Message", "Media", "Location")])
  }

  # Deleting string for omitted media "<Media omitted>" and the regex
  # for present media data
  chatA <- gsub(
    pattern = paste0("(*UTF)", media_omitted),
    x = chatlog,
    replacement = media_replace,
    perl = TRUE
  )

  # Cutting the textblock into individual messages (cut in front of the datetime)
  chat4 <- strsplit(chatA, datetime_indicator, perl = TRUE)
  chat4 <- unlist(chat4)

  # Replacing newline within messages
  chat5 <- rm_default(chat4,
    pattern = newline_indicator,
    replacement = newline_replace
  )

  ### We cut the message to form vectors for datetime, sender and the actual message

  # Splitting
  DateSplit <- stri_split_fixed(
    str = chat5,
    pattern = "]",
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
  DateTime <- substring(trimws(DateTime), 2)

  # Add the german AM/PM abbreviations and replace accordingly
  # so lubridate can parse it
  if (sum(grepl("morgens|vorm.|mittags|nachm.|abends|nachts",DateTime)) > 0) {

    DateTime <- gsub("morgens|vorm.|nachts", "AM",DateTime)
    DateTime <- gsub("mittags|nachm.|abends", "PM",DateTime)

  }

  DateTime <- parse_chat_timestamps(DateTime, date_order)

  # Extract Sender and encode correctly
  Sender <- sapply(SenderSplit, "[", 1)
  Sender <- trimws(Sender)

  # Extract Message
  Message <- sapply(SenderSplit, "[", 2)

  ###### Media

  # removing indicator string for attached files
  Media <- stri_split_regex(str = Message, pattern = media_indicator, n = 2)
  Media[which(sapply(Media, length) == 1)] <- NA
  Media <- sapply(Media, "[", 2)
  Media <- substr(Media, 1, nchar(Media) - 1)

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

  # returning parsed Result
  return(Result)
}
