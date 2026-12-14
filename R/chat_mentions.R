mention_name_key <- function(x) stringi::stri_trim_both(normalize_export_text(x))

unambiguous_mention_names <- function(participants) {
  key <- mention_name_key(participants)
  !duplicated(key) & !duplicated(key, fromLast = TRUE)
}

extract_chat_mentions <- function(message, sender) {
  mentions <- rep(list(character()), length(message))
  rows <- which(stringi::stri_detect_fixed(message, "@") & sender != "WhatsApp System Message")
  if (!length(rows)) return(mentions)

  # WhatsApp uses directional isolates for member tags and a double @
  # for the group-wide tag. Ordinary @ text and email are left alone.
  pattern <- "(?<!@)@[\u2066-\u2068]([^\u2066-\u2069\r\n]+)\u2069"
  captured <- stringi::stri_match_all_regex(message[rows], pattern, omit_no_match = TRUE)
  participants <- unique(sender[!is.na(sender) & sender != "WhatsApp System Message"])
  names <- mention_name_key(participants)
  aliases <- sub("^~ *", "", names)
  unique_name <- unambiguous_mention_names(participants)
  unique_alias <- !duplicated(aliases) & !duplicated(aliases, fromLast = TRUE)

  mentions[rows] <- lapply(captured, function(matches) {
    display <- mention_name_key(matches[, 2L])
    display <- display[nzchar(display)]
    if (!length(display)) return(character())
    exact <- match(display, names)
    alias <- match(sub("^~ *", "", display), aliases)
    exact[!unique_name[exact] %in% TRUE] <- NA_integer_
    alias[!unique_alias[alias] %in% TRUE] <- NA_integer_
    resolved <- participants[ifelse(is.na(exact), alias, exact)]
    paste0("@", ifelse(is.na(resolved), display, resolved))
  })
  mentions
}

anonymize_chat_mentions <- function(mentions, sender, anonymous_sender) {
  rows <- which(lengths(mentions) > 0L)
  if (!length(rows)) return(mentions)
  people <- !is.na(sender) & !duplicated(sender) & sender != "WhatsApp System Message"
  participants <- sender[people]
  labels <- anonymous_sender[people]
  labels[!unambiguous_mention_names(participants)] <- NA_character_
  mentions[rows] <- lapply(mentions[rows], function(tags) {
    anon <- labels[match(sub("^@", "", tags), participants)]
    paste0("@", anon[!is.na(anon)], recycle0 = TRUE)
  })
  mentions
}
