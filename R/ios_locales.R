# Brackets, digits and separators delimit headers. Text between the date and
# clock may be a localized day period or connector (e.g. Finnish "klo").
ios_date <- "\\p{Nd}{1,4}[/.-]\\p{Nd}{1,2}[/.-]\\p{Nd}{1,4}"
ios_clock <- "\\p{Nd}{1,2}[:.]\\p{Nd}{2}(?:[:.]\\p{Nd}{2})?"
ios_join <- "[\\h\\p{L}\\p{M}\\p{Cf}.,\u060c\u05f3]{0,20}"
ios_stamp <- paste0("\\[", ios_join, "(?:", ios_date, ios_join, ios_clock,
                    "|", ios_clock, ios_join, ios_date, ")", ios_join, "\\]")
ios_header <- paste0("(?m)^[\\h\u200e\u200f\ufeff]*", ios_stamp, "\\h*")

ios_url <- paste0("(?i)\\b(?:https?://|ftp://|www\\.)",
                  "(?:[^\\s()<>\u200e\u200f]|\\([^\\s()<>]*\\))+(?<![.,;!])")

ios_profile_rows <- function(table) {
  table[!is.na(table$Locale) & nzchar(table$Locale) & endsWith(table$Settings, "ios"), , drop = FALSE]
}

ios_legacy_opening <- function(chat) {
  # Historical group exports and the original group generator have a bare
  # opening notice. Modern one-to-one exports attribute it to a participant.
  first <- strip_export_direction_marks(stringi::stri_extract_first_regex(chat, "^[^\r\n]*"))
  stringi::stri_detect_regex(first, paste0("^\\h*", ios_timestamp_pattern,
    "\\h*(?:Messages and calls are end-to-end encrypted|Nachrichten und Anrufe sind Ende-zu-Ende)"))
}

ios_date_values <- function(dates, date_order) {
  distinct <- unique(dates)
  parts <- stringi::stri_split_regex(distinct, "[/.-]", simplify = TRUE)
  as_order <- function(order) {
    ix <- match(c("y", "m", "d"), strsplit(order, "", fixed = TRUE)[[1L]])
    year <- as.integer(parts[, ix[1L]])
    short <- nchar(parts[, ix[1L]]) <= 2L
    year[short] <- year[short] + ifelse(year[short] <= 68L, 2000L, 1900L)
    iso <- sprintf("%04d-%02d-%02d", year, as.integer(parts[, ix[2L]]), as.integer(parts[, ix[3L]]))
    result <- as.Date(iso, format = "%Y-%m-%d")
    result[is.na(result) | format(result, "%Y-%m-%d") != iso |
             nchar(parts[, ix[2L]]) > 2L | nchar(parts[, ix[3L]]) > 2L] <- NA
    result
  }
  if (date_order == "auto") {
    orders <- if (any(nchar(parts[, 1L]) == 4L)) "ymd" else c("dmy", "mdy")
    valid <- Filter(function(x) !anyNA(x), lapply(orders, as_order))
    if (!length(valid)) stop("No single date order works for this export.", call. = FALSE)
    if (length(valid) == 2L && any(valid[[1L]] != valid[[2L]])) {
      warning('Ambiguous dates in this export. Assuming day/month/year. Set date_order = "mdy" for US dates or "dmy" to confirm day/month/year.', call. = FALSE)
    }
    result <- valid[[1L]]
  } else {
    result <- as_order(date_order)
    if (anyNA(result)) stop(sprintf('Timestamp is invalid for date_order = "%s".', date_order), call. = FALSE)
  }
  as.POSIXct(result[match(dates, distinct)], tz = "UTC")
}

ios_timestamps <- function(stamps, profiles, date_order) {
  text <- ascii_export_digits(normalize_export_text(stamps))
  dates <- stringi::stri_extract_first_regex(text, ios_date)
  rest <- stringi::stri_replace_first_regex(text, ios_date, "")
  fields <- stringi::stri_match_first_regex(rest, "(\\d{1,2})[:.](\\d{2})(?:[:.](\\d{2}))?")
  period <- stringi::stri_replace_first_regex(rest, ios_clock, "")
  period <- stringi::stri_replace_all_regex(period, "\\bklo\\b|[\\[\\] ,\u060c]", "")
  normalize_period <- function(x) tolower(stringi::stri_replace_all_fixed(normalize_export_text(x), " ", ""))
  period <- normalize_period(period)
  am <- normalize_period(c(profiles$AM, "am", "morgens", "vorm.", "nachts"))
  pm <- normalize_period(c(profiles$PM, "pm", "mittags", "nachm.", "abends"))
  if (any(!period %in% c("", am, pm))) stop("Unrecognized iPhone day-period marker.", call. = FALSE)
  half <- nzchar(period)
  hour <- as.integer(fields[, 2L])
  minute <- as.integer(fields[, 3L])
  second <- as.integer(fields[, 4L])
  second[is.na(second)] <- 0L
  if (anyNA(hour) || any(hour > 23L | minute > 59L | second > 59L | (half & (hour == 0L | hour > 12L)))) {
    stop("Invalid iPhone clock field.", call. = FALSE)
  }
  hour[half] <- hour[half] %% 12L + 12L * (period[half] %in% pm)
  ios_date_values(dates, date_order) + hour * 3600 + minute * 60 + second
}

ios_literal_pattern <- function(values) {
  paste0("\\Q", values, "\\E", collapse = "|")
}

parse_ios_localized <- function(chat, profiles, language, date_order, rpnl, classify = TRUE) {
  # In original exports CRLF separates records; a literal LF inside a
  # message can even precede a perfectly plausible bracketed timestamp.
  header <- paste0("[\\h\u200e\u200f\ufeff]*(", ios_stamp, ")\\h*")
  separator <- if (stringi::stri_detect_regex(chat, paste0("\r\n(?=", header, ")"))) "\r\n" else "\n"
  chat <- stringi::stri_replace_first_regex(chat, "\\A(?:[\\h\ufeff]*\r?\n)+", "")
  records <- stringi::stri_split_regex(chat, paste0(separator, "(?=", header, ")"))[[1L]]
  records[length(records)] <- sub("\\r?\\n\\z", "", records[length(records)], perl = TRUE)
  split <- stringi::stri_match_first_regex(records, paste0("(?s)\\A", header, "(.*)\\z"))
  if (anyNA(split[, 2L])) stop("Invalid or missing iPhone message header.", call. = FALSE)
  stamps <- split[, 2L]
  payload <- split[, 3L]
  parts <- stringi::stri_match_first_regex(payload, "(?s)\\A([^\\r\\n]+?):(?: |(?=[\u200e\u200f]|\\z))(.*)\\z")
  sender <- parts[, 2L]
  message <- parts[, 3L]
  available <- profiles
  if (language != "auto") {
    available <- switch(language, english = profiles[startsWith(profiles$Locale, "en-"), , drop = FALSE],
                        german = profiles[profiles$Locale == "de-DE", , drop = FALSE],
                        locale_profile_matches(profiles, language))
  }
  # The first notice usually identifies the app language. Several system
  # languages can produce the same WhatsApp localization.
  sample <- normalize_export_text(utils::head(ifelse(is.na(sender), payload, message), 12L))
  group_openings <- profile_opening_text(available$ObservedGroupSystem) %in% sample
  hits <- profile_opening_text(available$ObservedSystem) %in% sample
  created <- group_openings
  created[group_openings] <- vapply(available$ObservedGroupSystem[group_openings], function(value) {
    rules <- profile_pairs(value)
    any(matches_notice_templates(sample, normalize_export_text(rules[rules[, 1L] == "create|attributed", 2L])))
  }, logical(1L))
  hits <- if (any(created)) created else hits | group_openings
  if (any(hits)) available <- available[hits, , drop = FALSE]
  detected <- if (language != "auto") language else if (nrow(available) == 1L) available$Locale else "auto"
  stamp_time <- ios_timestamps(stamps, profiles, date_order)
  rules <- profile_pairs(available$ObservedSystem)
  body <- ifelse(is.na(sender), payload, message)
  normalized <- normalize_export_text(body)
  templates <- normalize_export_text(rules[, 2L])
  duration <- rules[, 1L] %in% c("video_duration", "voice_duration")
  templates[duration] <- stringi::stri_replace_all_regex(templates[duration], "\\p{Nd}+", "{number}")
  marked <- stringi::stri_detect_regex(body, "^\\h*[\u200e\u200f\u202a-\u202e]")
  has_marks <- any(marked)
  if (has_marks || any(created)) {
    group <- group_notice_templates(available, "attributed")
    group_text <- normalize_export_text(group[, 2L])
    group_call <- group[, 1L] %in% c("missed_voice", "missed_video", "voice_joined", "voice", "video")
    group_text[group_call] <- stringi::stri_replace_all_regex(group_text[group_call], "\\p{Nd}+", "{number}")
    templates <- c(templates, group_text)
  }
  candidates <- which(is.na(sender) | marked | !has_marks)
  system <- is.na(sender)
  system[candidates] <- system[candidates] | matches_notice_templates(normalized[candidates], templates)
  # Group notices from older English and German exports may also be
  # attributed to a sender in a contemporary export.
  legacy <- whatsapp_language_table()
  supported <- unique(sub("-.*", "", available$Locale))
  use <- c(en = "englishios", de = "germanios")
  legacy <- legacy[legacy$Settings %in% unname(use[intersect(supported, names(use))]), , drop = FALSE]
  if (nrow(legacy)) {
    patterns <- unique(unlist(legacy[, c(2:3, 9:25, 27:33, 35, 37:51)], use.names = FALSE))
    patterns <- setdiff(patterns, c("^null$", "^DasnTestyo$"))
    legacy_text <- stringi::stri_replace_all_regex(normalized[candidates], "\\r?\\n", "")
    system[candidates] <- system[candidates] | stringi::stri_detect_regex(legacy_text, paste(patterns, collapse = "|"))
  }
  notice <- ifelse(system, body, NA_character_)
  if (classify) {
    sender[system] <- "WhatsApp System Message"
    message[system] <- NA_character_
  } else {
    sender[is.na(sender)] <- payload[is.na(sender)]
  }
  message[message %in% ""] <- NA_character_

  # Match terminal attachment wrappers or marked omission text. Captions
  # precede these markers, sometimes without a separating space (Chinese).
  flat <- message
  markers <- profile_lines(available$ObservedAttached)
  if (!has_marks) markers <- unique(strip_export_direction_marks(markers))
  patterns <- gsub("{file}", "\\E((?:[^<>/\\r\\n]+\\.[[:alnum:]]{1,12}|[0-9]{8}-[^<>/\\r\\n]+))\\Q", paste0("\\Q", markers, "\\E\\z"), fixed = TRUE)
  media <- rep(NA_character_, length(message))
  candidates <- which(stringi::stri_detect_fixed(message, "<"))
  for (pattern in patterns) {
    if (!length(candidates)) break
    m <- stringi::stri_match_last_regex(message[candidates], pattern)
    ok <- !is.na(m[, 1L])
    rows <- candidates[ok]
    media[rows] <- m[ok, 2L]
    flat[rows] <- stringi::stri_sub(message[rows], 1L, stringi::stri_length(message[rows]) - stringi::stri_length(m[ok, 1L]))
    candidates <- candidates[!ok]
  }
  omitted <- profile_lines(available$ObservedOmitted)
  if (length(omitted)) {
    boundary <- if (has_marks) "[\u200e\u200f]+" else "(?:[\u200e\u200f]+|\\A)"
    marker <- paste0(boundary, "(", ios_literal_pattern(unique(strip_export_direction_marks(omitted))), ")\\z")
    m <- stringi::stri_match_last_regex(message, marker)
    rows <- which(!is.na(m[, 1L]) & is.na(media))
    media[rows] <- m[rows, 2L]
    flat[rows] <- stringi::stri_sub(message[rows], 1L, stringi::stri_length(message[rows]) - stringi::stri_length(m[rows, 1L]))
  }
  # Document metadata may precede the marker: filename, bullet and page count.
  # Keep user captions for photos/videos, but don't count a document name as prose.
  documents <- !is.na(media) & (!is.na(flat) & stringi::stri_detect_regex(flat, "\\.[[:alnum:]]{1,12} \u2022 "))
  doc_omissions <- normalize_export_text(available$DocumentOmitted)
  documents <- documents | normalize_export_text(media) %in% doc_omissions
  filename <- sub("^[0-9]{8}-", "", media)
  prefix <- stringi::stri_trim_both(strip_export_direction_marks(flat))
  documents <- documents | (!is.na(media) & !is.na(prefix) & tolower(prefix) == tolower(filename))
  flat[which(documents)] <- NA_character_
  prefixes <- normalize_export_text(sub("{url}", "", profile_lines(available$ObservedLocation), fixed = TRUE))
  pattern <- paste0("\\A(?:", ios_literal_pattern(prefixes), "|[^\\r\\n]+: )(https?://maps\\.google\\.com/\\?q=-?[0-9.]+,-?[0-9.]+)\\z")
  location <- stringi::stri_match_first_regex(normalize_export_text(message), pattern)[, 2L]
  if (nrow(legacy)) {
    old_location <- unique(c(legacy$LiveLocation, legacy$FoursquareLoc))
    m <- stringi::stri_extract_first_regex(normalize_export_text(message), paste(old_location, collapse = "|"))
    fill <- is.na(location) & !is.na(m)
    location[fill] <- m[fill]
  }
  flat[!is.na(location)] <- NA_character_
  edits <- profile_lines(available$EditedMarker)
  if (length(edits)) {
    flat <- stringi::stri_replace_last_regex(flat, paste0("(?:", ios_literal_pattern(edits), ")\\z"), "")
  }
  flatten_lines <- function(x) stringi::stri_replace_all_fixed(x, c("\r\n", "\n"), rpnl, vectorize_all = FALSE)
  result <- data.frame(DateTime = stamp_time, Sender = sender, Message = flatten_lines(message), Media = media,
                       Location = location, SystemMessage = flatten_lines(notice), stringsAsFactors = FALSE)
  attr(result, "flat_input") <- stringi::stri_replace_all_regex(flat, "\\r?\\n", " ")
  attr(result, "language") <- detected
  result
}

# Date formats are independent of language in iOS Settings. Use sprintf to
# keep unpadded fields portable across Windows and POSIX strftime versions.
ios_date_formats <- c(DF01 = "%d/%d/%02d", DF02 = "%d/%d/%02d", DF03 = "%d/%d/%04d",
                      DF04 = "%02d/%02d/%04d", DF05 = "%02d.%02d.%04d", DF06 = "%02d-%02d-%04d",
                      DF07 = "%04d/%d/%d", DF08 = "%04d.%02d.%02d", DF09 = "%04d-%02d-%02d")

ios_fixture_profile <- function(language, time_format, media_excluded, date_format) {
  profiles <- ios_profile_rows(whatsapp_language_table())
  language <- switch(language, english = "en-US", german = "de-DE", language)
  profile <- locale_profile_matches(profiles, language)
  if (nrow(profile) != 1L) stop("Unknown iPhone fixture locale.", call. = FALSE)
  profile <- as.list(profile)
  profile$timestamp <- profile[[if (time_format == "24h") "Timestamp24" else "Timestamp12"]]
  if (!nzchar(profile$timestamp)) {
    stop(sprintf("No real %s iPhone header is available for locale %s.", time_format, profile$Locale), call. = FALSE)
  }
  default <- stringi::stri_extract_first_regex(profile$timestamp, "DF[0-9]{2}")
  profile$date_format <- if (is.null(date_format)) default else date_format
  profile$timestamp <- sub(default, "date", profile$timestamp, fixed = TRUE)
  profile$system <- profile_pairs(profile$ObservedSystem)
  profile$media <- profile_lines(if (media_excluded) profile$ObservedOmitted else profile$ObservedAttached)
  profile$location <- sub("{url}", "", profile_lines(profile$ObservedLocation), fixed = TRUE)
  profile
}

format_ios_fixture_times <- function(timestamps, profile, time_format) {
  time <- as.POSIXlt(timestamps, tz = "UTC")
  year <- time$year + 1900L
  month <- time$mon + 1L
  day <- time$mday
  fmt <- profile$date_format
  order <- switch(fmt, DF01 = , DF03 = "mdy", DF07 = , DF08 = , DF09 = "ymd", "dmy")
  if (fmt %in% c("DF01", "DF02")) year <- year %% 100L
  fields <- list(y = year, m = month, d = day)[strsplit(order, "", fixed = TRUE)[[1L]]]
  date <- do.call(sprintf, c(ios_date_formats[[fmt]], unname(fields)))
  hour <- time$hour
  text <- strftime(timestamps, profile$timestamp, tz = "UTC")
  if (time_format == "ampm") {
    period <- ifelse(hour < 12L, profile$AM, profile$PM)
    text <- stringi::stri_replace_first_fixed(text, "{period}", period)
    hour <- (hour + 11L) %% 12L + 1L
  }
  text <- stringi::stri_replace_first_fixed(text, "{hour2}", sprintf("%02d", hour))
  text <- stringi::stri_replace_first_fixed(text, "{hour}", as.character(hour))
  text <- stringi::stri_replace_first_fixed(text, "{date}", date)
  zero <- utf8ToInt(profile$Zero)
  if (zero != 48L) text <- chartr("0123456789", intToUtf8(zero + 0:9), text)
  paste0("[", text, "] ")
}
