strip_export_direction_marks <- function(value) {
  value <- stringi::stri_trans_nfc(value)
  stringi::stri_replace_all_regex(value, "[\\u061c\\u200e\\u200f\\u202a-\\u202e\\u2066-\\u2069\\ufeff]", "")
}

normalize_export_text <- function(value) {
  stringi::stri_replace_all_regex(strip_export_direction_marks(value), "\\h+", " ")
}

ascii_export_digits <- function(value) {
  digits <- c("\u0660\u0661\u0662\u0663\u0664\u0665\u0666\u0667\u0668\u0669", "\u06f0\u06f1\u06f2\u06f3\u06f4\u06f5\u06f6\u06f7\u06f8\u06f9", "\u0966\u0967\u0968\u0969\u096a\u096b\u096c\u096d\u096e\u096f", "\u09e6\u09e7\u09e8\u09e9\u09ea\u09eb\u09ec\u09ed\u09ee\u09ef", "\u1040\u1041\u1042\u1043\u1044\u1045\u1046\u1047\u1048\u1049")
  chartr(paste0(digits, collapse = ""), strrep("0123456789", length(digits)), value)
}

# Assemble and cache the tables by locale and platform before reading messages.
assemble_language_profiles <- function(rules, locales, timestamps) {
  rules <- unique(rules[do.call(order, c(unname(as.list(rules)), method = "radix")), ])
  profile <- paste0(rules$Language, rules$OS)
  profiles <- paste0(locales$Language, locales$OS)
  timestamp_id <- paste0(timestamps$Language, timestamps$OS)
  if (anyDuplicated(profiles) || any(!profile %in% profiles) ||
      any(!timestamp_id %in% profiles)) {
    stop("Export rules and timestamp formats must refer to a known locale and OS.", call. = FALSE)
  }

  keys <- rules$Key
  qualified <- nzchar(rules$Qualifier)
  keys[qualified] <- paste(keys[qualified], rules$Qualifier[qualified], sep = "|")
  keyed <- nzchar(keys)
  values <- rules$Value
  values[keyed] <- paste(keys[keyed], values[keyed], sep = "\t")

  fill <- function(values, ids) {
    cells <- split(values, ids)
    out <- rep("", length(profiles))
    out[match(names(cells), profiles)] <- vapply(cells, paste, "", collapse = "\n")
    out
  }
  fields <- unique(rules$Field)
  index <- match(profile, profiles) + (match(rules$Field, fields) - 1L) * length(profiles)
  has_value <- nzchar(rules$Value)
  cells <- split(values[has_value], index[has_value])
  profiles_by_field <- matrix("", nrow = length(profiles), ncol = length(fields),
                             dimnames = list(NULL, fields))
  profiles_by_field[as.integer(names(cells))] <- vapply(cells, paste, "", collapse = "\n")
  result <- data.frame(Settings = profiles, profiles_by_field, stringsAsFactors = FALSE)
  result$Locale <- fill(locales$Language, profiles)
  result$LanguageName <- fill(locales$LanguageName, profiles)
  result$DateOrder <- fill(locales$DateOrder, profiles)
  result$Zero <- fill(locales$Zero, profiles)

  templates <- nzchar(timestamps$Format)
  clock24 <- templates & timestamps$TimestampFormat == "24h"
  clock12 <- templates & timestamps$TimestampFormat == "ampm"
  formats <- timestamps$Format
  default_date <- nzchar(timestamps$DateFormat)
  formats[default_date] <- stringi::stri_replace_first_fixed(
    formats[default_date], "{date}", paste0("{", timestamps$DateFormat[default_date], "}")
  )
  result$Timestamp24 <- fill(formats[clock24], timestamp_id[clock24])
  result$Timestamp12 <- fill(formats[clock12], timestamp_id[clock12])
  result$AM <- fill(timestamps$AM[clock12], timestamp_id[clock12])
  result$PM <- fill(timestamps$PM[clock12], timestamp_id[clock12])
  signatures <- timestamps$Signature
  qualified <- nzchar(timestamps$Hour)
  signatures[qualified] <- paste(signatures[qualified], timestamps$Hour[qualified], sep = "|")
  periods <- ifelse(timestamps$TimestampFormat == "24h", "24", timestamps$Period)
  for (chat_type in c("1on1", "group")) {
    take <- timestamps$ChatType == chat_type
    field <- if (chat_type == "group") "GroupClockPatterns" else "ClockPatterns"
    result[[field]] <- fill(paste(signatures[take], periods[take], sep = "\t"),
                            timestamp_id[take])
  }

  for (field in fields) {
    take <- rules$Field == field & nzchar(rules$Pattern)
    if (!any(take)) next
    patterns <- rules$Pattern[take]
    if (field %in% c("ObservedSystem", "ObservedGroupSystem")) {
      patterns <- paste(keys[take], patterns, sep = "\t")
    }
    result[[paste0(field, "Pattern")]] <- fill(patterns, profile[take])
  }

  # These literal messages are evidence of the export locale wherever they
  # occur. Templates containing dynamic fields are matched by the parser.
  notice <- rules$Field %in% c("ObservedSystem", "ObservedGroupSystem",
                               "ObservedOmitted", "ObservedLiveLocation")
  literal <- notice & has_value & !grepl("{", rules$Value, fixed = TRUE)
  result$LocaleEvidence <- fill(normalize_export_text(rules$Value[literal]), profile[literal])
  result
}

whatsapp_language_table <- local({
  cache <- new.env(parent = emptyenv())
  function() {
    if (is.null(cache$table)) {
      read_table <- function(file) {
        path <- system.file("extdata", "parser", file, package = "WhatsR",
                            mustWork = TRUE)
        utils::read.csv(path, fileEncoding = "UTF-8", colClasses = "character",
                        na.strings = character())
      }
      cache$table <- assemble_language_profiles(
        read_table("Languages.csv"), read_table("Locales.csv"),
        read_table("TimestampFormats.csv")
      )
    }
    cache$table
  }
})

locale_profile_matches <- function(profiles, language) {
  language <- tolower(language)
  alias <- c(english = "en", german = "de")
  keep <- if (language %in% names(alias)) {
    startsWith(tolower(profiles$Locale), paste0(alias[[language]], "-"))
  } else {
    tolower(profiles$Locale) == language | tolower(profiles$LanguageName) == language
  }
  profiles[keep, , drop = FALSE]
}

# Report only what the matching export formats have in common.
export_language <- function(language, locales) {
  if (language != "auto") return(language)
  locales <- unique(locales)
  if (length(locales) == 1L) return(locales)
  languages <- unique(sub("-.*", "", locales))
  if (length(languages) == 1L) languages else NA_character_
}

profile_lines <- function(values) {
  unique(unlist(strsplit(values[!is.na(values) & nzchar(values)], "\n", fixed = TRUE), use.names = FALSE))
}

profile_pairs <- function(values) {
  lines <- profile_lines(values)
  if (!length(lines)) return(matrix(character(), ncol = 2L))
  do.call(rbind, stringi::stri_split_fixed(lines, "\t", n = 2L))
}

matches_notice_patterns <- function(text, patterns) {
  if (!length(patterns)) return(rep(FALSE, length(text)))
  patterns <- unique(patterns)
  literal <- startsWith(patterns, "\\A\\Q") & endsWith(patterns, "\\E\\z") &
    stringi::stri_count_fixed(patterns, "\\Q") == 1L &
    stringi::stri_count_fixed(patterns, "\\E") == 1L
  matched <- text %in% substring(patterns[literal], 5L, nchar(patterns[literal]) - 4L)
  candidates <- which(!matched & !is.na(text))
  variable <- patterns[!literal]
  if (length(variable) && length(candidates)) {
    matched[candidates] <- stringi::stri_detect_regex(text[candidates], paste(variable, collapse = "|"))
  }
  matched
}

notice_locale_scores <- function(profiles, payload, body) {
  evidence <- strsplit(profiles$LocaleEvidence, "\n", fixed = TRUE)
  text <- intersect(unique(c(payload, body)), unique(unlist(evidence, use.names = FALSE)))
  vapply(evidence, function(strings) sum(unique(strings) %in% text), integer(1L))
}

notice_patterns <- function(profiles, scope, group_only = FALSE) {
  values <- profiles$ObservedGroupSystemPattern
  if (!group_only) values <- c(values, profiles$ObservedSystemPattern)
  rules <- profile_pairs(values)
  match_scope <- sub("^[^|]+[|]", "", rules[, 1L])
  allowed <- if (scope == "sender") scope else c(scope, "either")
  rules <- rules[match_scope %in% allowed, , drop = FALSE]
  rules[, 1L] <- sub("[|].*$", "", rules[, 1L])
  rules
}

group_notice_patterns <- function(profiles, style) {
  notice_patterns(profiles, style, group_only = TRUE)
}

private_media_type <- function(media) {
  extension <- stringi::stri_extract_last_regex(media, "(?<=\\.)[A-Za-z0-9]{1,10}$")
  unname(ifelse(is.na(extension) & !is.na(media), "Media omitted", extension))
}
