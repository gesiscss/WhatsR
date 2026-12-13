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

whatsapp_language_table <- local({
  cache <- new.env(parent = emptyenv())
  function() {
    if (is.null(cache$table)) {
      cache$table <- utils::read.csv(system.file("Languages.csv", package = "WhatsR"),
                                    fileEncoding = "UTF-8", stringsAsFactors = FALSE)
    }
    cache$table
  }
})

locale_profile_matches <- function(profiles, language) {
  profiles[tolower(profiles$Locale) == tolower(language) |
             tolower(profiles$LanguageName) == tolower(language), , drop = FALSE]
}

profile_lines <- function(values) {
  unique(unlist(strsplit(values[!is.na(values) & nzchar(values)], "\n", fixed = TRUE), use.names = FALSE))
}

profile_pairs <- function(values) {
  lines <- profile_lines(values)
  if (!length(lines)) return(matrix(character(), ncol = 2L))
  do.call(rbind, stringi::stri_split_fixed(lines, "\t", n = 2L))
}

matches_notice_templates <- function(text, templates) {
  placeholders <- c("{person}", "{other}", "{actor}", "{group}", "{group_alt}", "{event}", "{number}")
  variable <- stringi::stri_detect_fixed(templates, "{")
  matched <- text %in% templates[!variable]
  if (any(variable)) {
    pattern <- paste0("\\A\\Q", templates[variable], "\\E\\z")
    for (placeholder in placeholders) {
      replacement <- if (placeholder == "{number}") "\\E\\p{Nd}+\\Q" else "\\E[^\\r\\n]+?\\Q"
      pattern <- gsub(placeholder, replacement, pattern, fixed = TRUE)
    }
    candidates <- !matched & !is.na(text)
    matched[candidates] <- stringi::stri_detect_regex(
      text[candidates], paste(unique(pattern), collapse = "|")
    )
  }
  matched
}

profile_opening_text <- function(values) {
  normalize_export_text(sub("(?s)^[^\t]*\t([^\n]*).*", "\\1", values, perl = TRUE))
}

group_notice_templates <- function(profiles, style) {
  rules <- profile_pairs(profiles$ObservedGroupSystem)
  rules <- rules[endsWith(rules[, 1L], paste0("|", style)), , drop = FALSE]
  rules[, 1L] <- sub("\\|.*$", "", rules[, 1L])
  rules
}

private_media_type <- function(media) {
  extension <- stringi::stri_extract_last_regex(media, "(?<=\\.)[A-Za-z0-9]{1,10}$")
  unname(ifelse(is.na(extension) & !is.na(media), "Media omitted", extension))
}
