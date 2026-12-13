android_date <- "\\p{Nd}{1,4}\\h*[/.-]\\h*\\p{Nd}{1,2}\\h*[/.-]\\h*\\p{Nd}{1,4}"
android_clock <- "\\p{Nd}{1,2}[:.]\\p{Nd}{2}(?::\\p{Nd}{2})?"
android_words <- "(?:[\\h.,\u060c\\p{L}\\p{M}]|-(?!\\h)){0,40}"
android_header <- paste0(
  "(?m)^[\\h\\p{Cf}]*(?<stamp>(?:",
  android_date, android_words, android_clock, android_words, "|",
  android_clock, "[\\h,\u060c]+", android_date, "[\\h.,\u060c]*", "))\\h+-\\h"
)

android_stamp_text <- function(value) {
  # A pair of spaces can stand in for an omitted clock period. Keep each
  # whitespace position while treating nonbreaking and ordinary spaces alike.
  stringi::stri_replace_all_regex(strip_export_direction_marks(value), "\\h", " ")
}

android_signature <- function(value) {
  stringi::stri_replace_all_regex(android_stamp_text(value), "\\p{Nd}+", "%")
}

# Android uses the same line ending inside a message and between records.
# A blank line alone (e.g. at the end of a poll) is not evidence of quoting.
android_quoted_headers <- function(stamps, payload) {
  after_blank <- which(stringi::stri_detect_regex(payload, "\\r?\\n\\h*\\z")) + 1L
  i <- after_blank[after_blank < length(stamps)]
  if (!length(i)) return(integer())

  # Compare only the date delimiters and four-digit year position. A real
  # change of hour, day, AM/PM marker or number of padding digits is normal.
  date_layout <- function(x) {
    date <- stringi::stri_extract_first_regex(x, android_date)
    android_signature(stringi::stri_replace_all_regex(date, "\\p{Nd}{4}", "YYYY"))
  }
  prev <- i - 1L
  next_row <- i + 1L
  before <- date_layout(stamps[prev])
  foreign <- before == date_layout(stamps[next_row]) & before != date_layout(stamps[i])
  # Even a same-format quote can sit between two messages from the very
  # same minute. Require a different timestamp and an otherwise unseen author.
  isolated <- stamps[prev] == stamps[next_row] & stamps[i] != stamps[prev]
  # A pasted timestamp may use the same style, but jump to a different
  # date between two records from one day.
  dates <- stringi::stri_extract_first_regex(stamps, android_date)
  isolated <- isolated | (dates[prev] == dates[next_row] & dates[i] != dates[prev])
  if (any(isolated, na.rm = TRUE)) {
    author <- stringi::stri_extract_first_regex(payload, "\\A[^\\r\\n]+?(?=:\\h)")
    recurring <- duplicated(author) | duplicated(author, fromLast = TRUE)
    isolated <- isolated & !is.na(author[i]) & !recurring[i]
  }
  i[which(foreign | isolated)]
}

android_timer_records <- function(body, sender, templates) {
  templates <- normalize_export_text(templates)
  peer <- grepl("{person}", templates, fixed = TRUE)
  matched <- body %in% templates[!peer]
  if (any(peer)) {
    # The repeated name in a peer timer notice is the attributed sender.
    # Compare names literally after normalizing writing-direction marks.
    author <- normalize_export_text(sender)
    rows <- which(!matched & !is.na(author) & nzchar(author) & stringi::stri_detect_fixed(body, author))
    named <- stringi::stri_replace_first_fixed(body[rows], author[rows], "{person}")
    matched[rows] <- named %in% templates[peer]
  }
  matched
}

android_profile_rows <- function(table) table[!is.na(table$Locale) & nzchar(table$Locale) & endsWith(table$Settings, "android"), , drop = FALSE]

android_timestamps <- function(stamps, profiles, date_order) {
  stamps <- android_stamp_text(stamps)
  sig <- android_signature(stamps)
  parts <- stringi::stri_extract_all_regex(ascii_export_digits(stamps), "\\d+")
  values <- t(vapply(parts, function(x) {
    if (length(x) == 5L) x <- c(x, "0")
    if (length(x) != 6L) stop("Unrecognized Android timestamp fields.", call. = FALSE)
    as.integer(x)
  }, integer(6L)))
  clock_first <- stringi::stri_detect_regex(stamps, "^\\p{Nd}{1,2}:\\p{Nd}{2}")
  hour <- ifelse(clock_first, values[, 1L], values[, 4L])
  minute <- ifelse(clock_first, values[, 2L], values[, 5L])
  second <- ifelse(clock_first & lengths(parts) == 6L, values[, 3L],
                   ifelse(clock_first, 0L, values[, 6L]))
  date_values <- values[, 1:3, drop = FALSE]
  if (any(clock_first)) {
    date_values[clock_first, ] <- t(vapply(parts[clock_first], function(x) {
      as.integer(utils::tail(x, 3L))
    }, integer(3L)))
  }
  periods <- profile_pairs(profiles$ClockPatterns)
  if (nrow(periods)) {
    periods[, 1L] <- android_stamp_text(periods[, 1L])
    offsets <- split(periods[, 2L], periods[, 1L])
    offsets <- vapply(offsets, function(x) if (length(unique(x)) == 1L) x[1L] else NA_character_, character(1L))
    shift <- unname(offsets[sig])
    by_hour <- unname(offsets[paste0(sig, "|", hour)])
    shift[!is.na(by_hour)] <- by_hour[!is.na(by_hour)]
  } else {
    shift <- rep(NA_character_, length(hour))
  }
  pm <- stringi::stri_detect_regex(stamps, "(?i)\\b(?:pm|nachm\\.|mittags|abends)\\s*$")
  am <- stringi::stri_detect_regex(stamps, "(?i)\\b(?:am|vorm\\.|morgens|nachts)\\s*$")
  shift[pm] <- "pm"
  shift[am] <- "am"
  if (any(hour > 23L | minute > 59L | second > 59L, na.rm = TRUE)) {
    stop("Invalid Android time field.", call. = FALSE)
  }
  # Only explicit 12-hour signatures reinterpret the hour 12.
  use_half_day <- shift %in% c("am", "pm") & hour <= 12L
  hour[use_half_day] <- hour[use_half_day] %% 12L + 12L * (shift[use_half_day] == "pm")
  unknown_period <- is.na(shift) & stringi::stri_detect_regex(stamps, "[\\p{L}&&[^\\u0433]]")
  if (any(unknown_period)) stop("Unrecognized Android day-period marker.", call. = FALSE)

  parse_order <- function(order) {
    positions <- match(c("y", "m", "d"), strsplit(order, "", fixed = TRUE)[[1L]])
    year <- date_values[, positions[1L]]
    year[year < 100L] <- year[year < 100L] + ifelse(year[year < 100L] <= 68L, 2000L, 1900L)
    month <- date_values[, positions[2L]]
    day <- date_values[, positions[3L]]
    iso <- sprintf("%04d-%02d-%02d", year, month, day)
    date <- as.Date(iso, format = "%Y-%m-%d")
    date[is.na(date) | format(date, "%Y-%m-%d") != iso] <- NA
    as.POSIXct(date, tz = "UTC") + hour * 3600 + minute * 60 + second
  }
  if (date_order != "auto") {
    result <- parse_order(date_order)
    if (anyNA(result)) stop(sprintf('Timestamp is invalid for date_order = "%s".', date_order), call. = FALSE)
    return(result)
  }
  preferred <- unique(profiles$DateOrder[nzchar(profiles$DateOrder)])
  orders <- c("dmy", "mdy", "ymd")
  if (length(preferred) == 1L) orders <- unique(c(preferred, orders))
  if (any(date_values[, 1L] >= 1000L)) orders <- c("ymd", "dmy", "mdy")
  possible <- lapply(orders, parse_order)
  valid <- which(!vapply(possible, anyNA, logical(1L)))
  if (!length(valid)) stop("No single date order works for this export.", call. = FALSE)
  first <- valid[1L]
  if (!(length(preferred) == 1L && orders[first] == preferred) && length(valid) > 1L &&
      any(vapply(possible[valid[-1L]], function(x) any(x != possible[[first]]), logical(1L)))) {
    if (orders[first] == "dmy") {
      warning('Ambiguous dates in this export. Assuming day/month/year. Set date_order = "mdy" for US dates or "dmy" to confirm day/month/year.', call. = FALSE)
    } else {
      warning(sprintf('Ambiguous dates in this export. Assuming date_order = "%s".', orders[first]), call. = FALSE)
    }
  }
  possible[[first]]
}

parse_android_localized <- function(chat, profiles, language, date_order, rpnl) {
  # Normalize only structural characters for locating the headers. Replacements
  # have the same character width, so offsets also index the original chat.
  header_text <- stringi::stri_replace_all_regex(chat, "[\\p{Cf}]", " ")
  headers <- stringi::stri_locate_all_regex(header_text, android_header, omit_no_match = TRUE)[[1L]]
  if (!nrow(headers)) stop("No Android message headers found.", call. = FALSE)
  stamps <- stringi::stri_sub(chat, headers[, 1L], headers[, 2L] - 3L)
  stamps <- stringi::stri_trim_both(android_stamp_text(stamps))
  extract_payload <- function(headers) {
    stop_at <- c(headers[-1L, 1L] - 1L, stringi::stri_length(chat))
    body <- stringi::stri_sub(chat, headers[, 2L] + 1L, stop_at)
    sub("\\r?\\n\\z", "", body, perl = TRUE)
  }
  payload <- extract_payload(headers)
  normalized <- normalize_export_text(payload)
  examples <- utils::head(normalized, 12L)
  one_to_one <- vapply(profiles$ObservedSystem, function(value) {
    rules <- profile_pairs(value)
    any(examples %in% normalize_export_text(rules[rules[, 1L] == "encryption", 2L]))
  }, logical(1L))
  group <- profile_opening_text(profiles$ObservedGroupSystem) %in% examples
  # The encryption notice can be identical in both kinds of chat. The
  # following group creation notice also helps distinguish shared locales.
  created <- group
  created[group] <- vapply(profiles$ObservedGroupSystem[group], function(value) {
    rules <- profile_pairs(value)
    any(examples %in% normalize_export_text(rules[rules[, 1L] == "create|whole", 2L]))
  }, logical(1L))
  available <- profiles
  if (language != "auto") {
    available <- locale_profile_matches(profiles, language)
  } else {
    opening <- if (any(created)) created else one_to_one | group
    if (any(opening)) available <- profiles[opening, , drop = FALSE]
  }
  if (any(created)) {
    available$ClockPatterns <- paste(available$GroupClockPatterns, available$ClockPatterns, sep = "\n")
    # Prefer the actually observed group clock when it identifies a locale.
    clock_evidence <- available$GroupClockPatterns
  } else {
    clock_evidence <- available$ClockPatterns
  }
  if (language == "auto") {
    # Comparing numeric values would hide whether a profile uses native digits.
    observed_zero <- stringi::stri_extract_first_regex(stamps[1L], "\\p{Nd}")
    numeric_value <- as.integer(ascii_export_digits(observed_zero))
    if (!is.na(numeric_value)) {
      digits <- available$Zero == intToUtf8(utf8ToInt(observed_zero) - numeric_value)
      if (any(digits)) {
        available <- available[digits, , drop = FALSE]
        clock_evidence <- clock_evidence[digits]
      }
    }
    rows <- unique(c(utils::head(seq_along(stamps), 12L), utils::tail(seq_along(stamps), 12L)))
    sigs <- unique(android_signature(stamps[rows]))
    fits <- vapply(clock_evidence, function(value) {
      patterns <- sub("\\|[0-9]+$", "", profile_pairs(value)[, 1L])
      all(sigs %in% android_stamp_text(patterns))
    }, logical(1L))
    if (any(fits)) available <- available[fits, , drop = FALSE]
    if (!any(opening) && !any(fits)) available <- profiles[FALSE, , drop = FALSE]
  }
  continuation <- android_quoted_headers(stamps, payload)
  if (nrow(available) && length(stamps) > 2L) {
    signatures <- android_signature(stamps)
    known <- profile_pairs(available$ClockPatterns)[, 1L]
    known <- android_stamp_text(sub("\\|[0-9]+$", "", known))
    unfamiliar <- which(!signatures %in% known)
    interior <- unfamiliar[unfamiliar > 1L & unfamiliar < length(stamps)]
    # Also handle foreign-format quotes without a blank line when both
    # flanking records carry the same recognized timestamp.
    foreign <- interior[stamps[interior - 1L] == stamps[interior + 1L] &
                        signatures[interior - 1L] %in% known]
    continuation <- union(continuation, foreign)
  }
  if (length(continuation)) {
    headers <- headers[-continuation, , drop = FALSE]
    stamps <- stamps[-continuation]
    payload <- extract_payload(headers)
    normalized <- normalize_export_text(payload)
  }
  time_profiles <- available
  if (!nrow(time_profiles)) {
    time_profiles <- profiles
    time_profiles$DateOrder <- ""
  }
  DateTime <- android_timestamps(stamps, time_profiles, date_order)
  parts <- stringi::stri_split_regex(payload, ":\\h", n = 2L, simplify = NA)
  if (ncol(parts) == 1L) parts <- cbind(parts, NA_character_)
  Sender <- parts[, 1L]
  Message <- parts[, 2L]
  body <- normalize_export_text(Message)
  systems <- profile_pairs(available$ObservedSystem)
  timer <- systems[, 1L] %in% c("timer_on", "timer_off")
  whole_notice <- matches_notice_templates(
    normalized, normalize_export_text(c(systems[!timer, 2L], group_notice_templates(available, "whole")[, 2L]))
  )
  system <- is.na(Message) | whole_notice |
    body %in% normalize_export_text(c(systems[systems[, 1L] == "deleted", 2L],
                                      group_notice_templates(available, "attributed")[, 2L])) |
    android_timer_records(body, Sender, systems[timer, 2L])
  SystemMessage <- rep(NA_character_, length(payload))
  SystemMessage[system] <- ifelse(is.na(Message[system]) | whole_notice[system], payload[system], Message[system])
  Sender[system] <- "WhatsApp System Message"
  Message[system] <- NA_character_
  attachment_marks <- profile_lines(available$ObservedAttached)
  omissions <- normalize_export_text(profile_lines(available$ObservedOmitted))
  media_line <- sub("\\r?\\n[\\s\\S]*", "", Message, perl = TRUE)
  Media <- rep(NA_character_, length(payload))
  flat <- Message
  normalized_media <- normalize_export_text(media_line)
  if (length(attachment_marks)) {
    payload_pattern <- paste0("\\A\\Q", normalize_export_text(attachment_marks), "\\E\\z")
    payload_pattern <- gsub("{file}", "\\E([^/\\r\\n]+?)\\Q", payload_pattern, fixed = TRUE)
    suffix <- stringi::stri_split_fixed(normalize_export_text(attachment_marks), "{file}", n = 2L, simplify = TRUE)[, 2L]
    candidates <- Reduce(`|`, lapply(suffix, function(x) endsWith(normalized_media, x)))
    candidates[is.na(candidates)] <- FALSE
    # Match each branch separately only on candidate attachment lines. The
    # original filename and caption remain available on the non-private view.
    for (pattern in payload_pattern) {
      rows <- which(candidates & is.na(Media))
      if (!length(rows)) break
      matches <- stringi::stri_match_first_regex(normalized_media[rows], pattern)
      Media[rows] <- matches[, 2L]
    }
  }
  attachments <- !is.na(Media)
  flat[attachments] <- sub("^[^\\r\\n]*(?:\\r?\\n|\\z)", "", flat[attachments], perl = TRUE)
  # Android repeats the document label after the attachment marker.
  document <- attachments & !is.na(flat) & normalize_export_text(flat) == Media
  flat[which(document)] <- NA_character_
  omitted <- normalize_export_text(media_line) %in% omissions
  Media[omitted] <- media_line[omitted]
  flat[omitted] <- sub("^[^\\r\\n]*(?:\\r?\\n|\\z)", "", flat[omitted], perl = TRUE)
  first_line <- normalize_export_text(media_line)
  location_templates <- profile_lines(available$ObservedLocation)
  loc_prefix <- normalize_export_text(stringi::stri_replace_last_fixed(location_templates, "{url}", ""))
  Location <- rep(NA_character_, length(payload))
  # Android can place a named location or address above its location line.
  last_line <- normalize_export_text(sub("^[\\s\\S]*\\r?\\n", "", Message, perl = TRUE))
  map_url <- "https?://maps\\.google\\.com/\\?q=-?[0-9.]+,-?[0-9.]+"
  coordinates <- stringi::stri_extract_first_regex(last_line, paste0("(?i)", map_url, "\\z"))
  prefixes <- sub(paste0("(?i)", map_url, "\\z"), "", last_line, perl = TRUE)
  sent_location <- !is.na(coordinates) & prefixes %in% loc_prefix
  Location[sent_location] <- coordinates[sent_location]
  live_location <- first_line %in% normalize_export_text(profile_lines(available$ObservedLiveLocation))
  Location[live_location] <- media_line[live_location]
  flat[sent_location] <- NA_character_
  flat[live_location] <- sub("^[^\\r\\n]*(?:\\r?\\n|\\z)", "", flat[live_location], perl = TRUE)
  replace_lf <- function(x) stringi::stri_replace_all_fixed(x, c("\r\n", "\n"), rpnl, vectorize_all = FALSE)
  result <- data.frame(DateTime, Sender, Message = replace_lf(Message), Media, Location,
                       SystemMessage = replace_lf(SystemMessage), stringsAsFactors = FALSE)
  attr(result, "flat_input") <- replace_lf(flat)
  result
}

android_fixture_profile <- function(language, time_format, media_excluded, n_media, n_locations) {
  profiles <- android_profile_rows(whatsapp_language_table())
  profile <- locale_profile_matches(profiles, language)
  if (nrow(profile) != 1L) stop("Unknown Android fixture locale.", call. = FALSE)
  profile <- as.list(profile)
  pattern <- profile[[if (time_format == "24h") "Timestamp24" else "Timestamp12"]]
  if (!nzchar(pattern)) {
    stop(sprintf("No real %s Android header is available for locale %s.",
                 time_format, profile$Locale), call. = FALSE)
  }
  profile$timestamp <- pattern
  profile$system <- profile_pairs(profile$ObservedSystem)
  profile$media <- profile_lines(if (media_excluded) profile$ObservedOmitted else profile$ObservedAttached)
  if (n_media > 0L && !length(profile$media)) {
    stop("No real media marker is available for this Android locale and export mode.", call. = FALSE)
  }
  profile$location <- stringi::stri_replace_last_fixed(
    profile_lines(profile$ObservedLocation), "{url}", ""
  )
  if (n_locations > 0L && !length(profile$location)) {
    stop("No real location marker is available for this Android locale.", call. = FALSE)
  }
  profile
}

# Pick an observed period spelling for group fixtures. Some locales use the
# same word at both ends of a day and disambiguate by hour.
android_group_fixture_clock <- function(timestamps, profile) {
  if (!grepl("{period}", profile$timestamp, fixed = TRUE)) {
    return(list(time = timestamps, period = NULL))
  }
  zone <- "UTC"
  clock <- as.POSIXlt(timestamps, tz = zone)
  hour <- clock$hour
  half <- ifelse(hour < 12L, "am", "pm")
  period <- ifelse(half == "am", profile$AM, profile$PM)
  skeleton <- android_signature(strftime(timestamps[1L], profile$timestamp, tz = zone))
  pieces <- stringi::stri_split_fixed(skeleton, "{period}")[[1L]]
  signatures <- profile_pairs(c(profile$GroupClockPatterns, profile$ClockPatterns))
  signatures[, 1L] <- android_stamp_text(signatures[, 1L])
  for (side in c("am", "pm")) {
    rows <- which(half == side)
    known <- signatures[signatures[, 2L] == side, 1L]
    default <- if (side == "am") profile$AM else profile$PM
    signature <- android_stamp_text(paste0(pieces[1L], default, pieces[2L]))
    if (signature %in% known) next
    other <- known[startsWith(known, pieces[1L]) & endsWith(known, pieces[2L]) & !grepl("|", known, fixed = TRUE)]
    if (length(other)) {
      period[rows] <- stringi::stri_sub(other[1L], nchar(pieces[1L]) + 1L, nchar(other[1L]) - nchar(pieces[2L]))
    } else {
      by_hour <- as.integer(sub("^.*[|]", "", known[startsWith(known, paste0(signature, "|"))]))
      allowed <- by_hour %% 12L + if (side == "am") 0L else 12L
      if (!length(allowed)) stop("No observed Android day period for this fixture format.", call. = FALSE)
      adjusted <- vapply(hour[rows], function(h) allowed[which.min(abs(allowed - h))], numeric(1L))
      clock$hour[rows] <- adjusted
    }
  }
  times <- as.POSIXct(clock, tz = zone)
  order <- order(times)
  list(time = times[order], period = period[order])
}

format_android_fixture_times <- function(timestamps, profile, period = NULL) {
  text <- strftime(timestamps, format = profile$timestamp, tz = "UTC")
  if (grepl("{period}", profile$timestamp, fixed = TRUE)) {
    if (is.null(period)) period <- ifelse(as.POSIXlt(timestamps, tz = "UTC")$hour < 12L, profile$AM, profile$PM)
    text <- stringi::stri_replace_first_fixed(text, "{period}", period)
  }
  zero <- utf8ToInt(profile$Zero)
  if (zero != 48L) text <- chartr("0123456789", intToUtf8(zero + 0:9), text)
  paste0(text, " - ")
}
