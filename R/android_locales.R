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

android_timer_records <- function(body, sender, patterns) {
  peer <- grepl("{person}", patterns, fixed = TRUE)
  matched <- matches_notice_patterns(body, patterns[!peer])
  if (any(peer)) {
    # The repeated name in a peer timer notice is the attributed sender.
    # Compare names literally after normalizing writing-direction marks.
    author <- normalize_export_text(sender)
    rows <- which(!matched & !is.na(author) & nzchar(author) & stringi::stri_detect_fixed(body, author))
    named <- stringi::stri_replace_first_fixed(body[rows], author[rows], "{person}")
    matched[rows] <- matches_notice_patterns(named, patterns[peer])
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
    # An unmarked 5 or 6 can mean PM in a Basque 12-hour export, but
    # the same numeric layout is used by many 24-hour clocks. Require
    # a matching day-period marker elsewhere before overriding that layout.
    if (!any(shift %in% c("am", "pm"))) by_hour[shift %in% "24"] <- NA_character_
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
    return(list(time = result, ambiguous_dates = NULL))
  }
  preferred <- unique(profiles$DateOrder[nzchar(profiles$DateOrder)])
  orders <- c("dmy", "mdy")
  if (length(preferred) == 1L) orders <- unique(c(preferred, orders))
  if (any(date_values[, 1L] >= 1000L)) orders <- c("ymd", "dmy", "mdy")
  possible <- lapply(orders, parse_order)
  valid <- which(!vapply(possible, anyNA, logical(1L)))
  # With a short first field, consider it a year only if the locale identifies
  # year-first dates or neither day/month arrangement can describe the export.
  if (!length(valid) && !"ymd" %in% orders) {
    year_first <- parse_order("ymd")
    if (!anyNA(year_first)) return(list(time = year_first, ambiguous_dates = NULL))
  }
  if (!length(valid)) stop("No single date order works for this export.", call. = FALSE)
  first <- valid[1L]
  ambiguous <- NULL
  if (!(length(preferred) == 1L && orders[first] == preferred) && length(valid) > 1L) {
    second_order <- valid[2L]
    rows <- which(possible[[first]] != possible[[second_order]])
    ambiguous <- ambiguous_date_order(rows, orders[first], orders[second_order])
  }
  list(time = possible[[first]], ambiguous_dates = ambiguous)
}

parse_android_localized <- function(chat, profiles, language, date_order, rpnl, classify = TRUE) {
  chat <- sub("^\ufeff+", "", chat)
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
  # Resolve the unambiguous quoted headers before examining locale evidence.
  continuation <- android_quoted_headers(stamps, payload)
  if (length(continuation)) {
    headers <- headers[-continuation, , drop = FALSE]
    stamps <- stamps[-continuation]
    payload <- extract_payload(headers)
  }

  available <- if (language == "auto") profiles else locale_profile_matches(profiles, language)
  available$ClockPatterns <- paste(available$GroupClockPatterns, available$ClockPatterns, sep = "\n")
  split_sender <- function(text) {
    parts <- stringi::stri_split_regex(text, ":\\h|:\\z", n = 2L, simplify = NA)
    if (ncol(parts) == 1L) parts <- cbind(parts, NA_character_)
    parts
  }
  parts <- split_sender(payload)
  normalized <- normalize_export_text(payload)
  body <- normalize_export_text(parts[, 2L])
  if (language == "auto") {
    scores <- notice_locale_scores(available, normalized, body)
    if (any(scores > 0L)) available <- available[scores == max(scores), , drop = FALSE]
  }

  # Clock signatures are independent of whether the export includes a group
  # creation notice. Use the distinct layouts anywhere in the transcript.
  signatures <- android_signature(stamps)
  known_signatures <- lapply(strsplit(available$ClockPatterns, "\n", fixed = TRUE), function(patterns) {
    patterns <- sub("\\t.*$", "", patterns)
    android_stamp_text(sub("\\|[0-9]+$", "", patterns))
  })
  known <- unique(unlist(known_signatures, use.names = FALSE))
  if (length(stamps) > 2L) {
    unfamiliar <- which(!signatures %in% known)
    interior <- unfamiliar[unfamiliar > 1L & unfamiliar < length(stamps)]
    foreign <- interior[stamps[interior - 1L] == stamps[interior + 1L] &
                        signatures[interior - 1L] %in% known]
    if (length(foreign)) {
      headers <- headers[-foreign, , drop = FALSE]
      stamps <- stamps[-foreign]
      signatures <- signatures[-foreign]
      payload <- extract_payload(headers)
      parts <- split_sender(payload)
      normalized <- normalize_export_text(payload)
      body <- normalize_export_text(parts[, 2L])
    }
  }
  time_profiles <- available
  if (language == "auto") {
    distinct <- unique(signatures)
    fits <- vapply(known_signatures, function(clock) all(distinct %in% clock), logical(1L))
    if (any(fits)) time_profiles <- available[fits, , drop = FALSE]
    # The digit set can distinguish otherwise identical Android clock layouts.
    observed <- unique(stringi::stri_extract_first_regex(stamps, "\\p{Nd}"))
    zero <- utf8ToInt(paste0(observed, collapse = "")) - as.integer(ascii_export_digits(observed))
    digit_match <- time_profiles$Zero %in% intToUtf8(zero[!is.na(zero)], multiple = TRUE)
    if (any(digit_match)) time_profiles <- time_profiles[digit_match, , drop = FALSE]
  }
  stamp_time <- android_timestamps(stamps, time_profiles, date_order)
  Sender <- parts[, 1L]
  Message <- parts[, 2L]
  Message[Message %in% ""] <- NA_character_
  whole_notice <- matches_notice_patterns(normalized, notice_patterns(available, "whole")[, 2L])
  attributed <- notice_patterns(available, "attributed")[, 2L]
  sender_bound <- notice_patterns(available, "sender")[, 2L]
  system <- is.na(parts[, 2L]) | whole_notice |
    matches_notice_patterns(body, attributed) |
    android_timer_records(body, Sender, sender_bound)
  SystemMessage <- rep(NA_character_, length(payload))
  SystemMessage[system] <- ifelse(is.na(parts[system, 2L]) | whole_notice[system], payload[system], Message[system])
  if (classify) {
    Sender[system] <- "WhatsApp System Message"
    Message[system] <- NA_character_
  }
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
      matched <- which(!is.na(matches[, 2L]))
      if (length(matched)) {
        # The matched filename is a prefix of the original line. Find the
        # start of the suffix using the same normalized text as the rule.
        for (i in matched) {
          line <- strip_export_direction_marks(media_line[rows[i]])
          size <- nchar(matches[i, 2L])
          # Match the normalized prefix without changing the original bytes.
          end <- size
          while (end < nchar(line) &&
                 nchar(normalize_export_text(substr(line, 1L, end))) < size) {
            end <- end + 1L
          }
          original <- substr(line, 1L, end)
          Media[rows[i]] <- if (identical(normalize_export_text(original), matches[i, 2L])) {
            original
          } else matches[i, 2L]
        }
      }
    }
  }
  attachments <- !is.na(Media)
  flat[attachments] <- sub("^[^\\r\\n]*(?:\\r?\\n|\\z)", "", flat[attachments], perl = TRUE)
  # Android repeats the document label after the attachment marker.
  document <- attachments & !is.na(flat) & normalize_export_text(flat) == normalize_export_text(Media)
  flat[which(document)] <- NA_character_
  omitted <- normalized_media %in% omissions |
    matches_notice_patterns(normalized_media, profile_lines(available$ObservedOmittedPattern))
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
  live_location <- first_line %in% normalize_export_text(profile_lines(available$ObservedLiveLocation)) |
    matches_notice_patterns(first_line, profile_lines(available$ObservedLiveLocationPattern))
  Location[live_location] <- media_line[live_location]
  location_patterns <- profile_lines(available$ObservedLocationPattern)
  if (length(location_patterns)) {
    foursquare <- stringi::stri_extract_first_regex(normalize_export_text(Message),
                                                   paste(location_patterns, collapse = "|"))
    use <- is.na(Location) & !is.na(foursquare)
    Location[use] <- foursquare[use]
    flat[use] <- NA_character_
  }
  flat[sent_location] <- NA_character_
  flat[live_location] <- sub("^[^\\r\\n]*(?:\\r?\\n|\\z)", "", flat[live_location], perl = TRUE)
  replace_lf <- function(x) stringi::stri_replace_all_fixed(x, c("\r\n", "\n"), rpnl, vectorize_all = FALSE)
  result <- data.frame(DateTime = stamp_time$time, Sender, Message = replace_lf(Message), Media, Location,
                       SystemMessage = replace_lf(SystemMessage), stringsAsFactors = FALSE)
  attr(result, "ambiguous_dates") <- stamp_time$ambiguous_dates
  attr(result, "flat_input") <- replace_lf(flat)
  attr(result, "language") <- export_language(language, time_profiles$Locale)
  result
}

android_fixture_profile <- function(language, time_format, media_excluded, n_media, n_locations) {
  profiles <- android_profile_rows(whatsapp_language_table())
  language <- switch(language, english = "en-US", german = "de-DE", language)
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
  skeleton <- android_signature(format_android_fixture_clock(timestamps[1L], profile$timestamp))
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

# Format the package's numeric clock templates without OS-specific strftime flags.
format_android_fixture_clock <- function(timestamps, template) {
  clock <- as.POSIXlt(timestamps, tz = "UTC")
  hour12 <- (clock$hour + 11L) %% 12L + 1L
  fields <- list(
    "%Y" = sprintf("%04d", clock$year + 1900L),
    "%y" = sprintf("%02d", (clock$year + 1900L) %% 100L),
    "%m" = sprintf("%02d", clock$mon + 1L),
    "%d" = sprintf("%02d", clock$mday),
    "%H" = sprintf("%02d", clock$hour),
    "%I" = sprintf("%02d", hour12),
    "%M" = sprintf("%02d", clock$min),
    "%-m" = as.character(clock$mon + 1L),
    "%-d" = as.character(clock$mday),
    "%-H" = as.character(clock$hour),
    "%-I" = as.character(hour12)
  )
  tokens <- names(fields)
  parts <- stringi::stri_split_regex(template, "(?=%)|(?<=%[a-zA-Z])|(?<=%-[a-zA-Z])")[[1L]]
  do.call(paste0, lapply(parts, function(part) {
    if (part %in% tokens) fields[[part]] else enc2utf8(part)
  }))
}

format_android_fixture_times <- function(timestamps, profile, period = NULL) {
  text <- format_android_fixture_clock(timestamps, profile$timestamp)
  if (grepl("{period}", profile$timestamp, fixed = TRUE)) {
    if (is.null(period)) period <- ifelse(as.POSIXlt(timestamps, tz = "UTC")$hour < 12L, profile$AM, profile$PM)
    text <- stringi::stri_replace_first_fixed(text, "{period}", period)
  }
  zero <- utf8ToInt(profile$Zero)
  if (zero != 48L) text <- chartr("0123456789", intToUtf8(zero + 0:9), text)
  paste0(text, " - ")
}
