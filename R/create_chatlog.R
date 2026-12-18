#' @title Creating test data in the structure of 'WhatsApp' chat logs
#'
#' @description Creates a .txt file in the working directory that has the same structure as chat logs exported from 'WhatsApp'. Messages have a timestamp, sender name and message body
#' containing lorem ipsum, emoji, links, smilies, location, omitted media files, linebreaks, self-deleting photos, and WhatsApp System Messages. Timestamps are formatted according to specified phone operating system and
#' time format settings. WhatsApp System Messages are formatted according to specified phone operating system and language.
#' @param n_messages Total number of generated messages. Every chat includes
#'   the system notices for its locale and dedicated multilingual and formatting
#'   examples. The minimum also accounts for requested message features and
#'   consent posts.
#' @param n_chatters Number of distinct chatters with at least one generated user message.
#' @param n_emoji Number of user messages to which emoji are added.
#' @param n_diff_emoji Size of the emoji pool used to generate emoji messages. Can be 0 when no emoji messages are requested.
#' @param n_links Number of user messages to which links are added.
#' @param n_locations Number of location messages.
#' @param n_smilies Number of user messages to which smilies are added.
#' @param n_diff_smilies Size of the smiley pool used to generate smiley messages. Can be 0 when no smiley messages are requested.
#' @param n_media Number of user messages with an attachment or an omitted-media indicator.
#' @param media_excluded Whether media files were excluded in simulated export or not. Default is TRUE.
#' @param n_sdp Number of user messages with a self-deleting photo indicator.
#' @param n_deleted Number of additional deleted-message notices.
#' @param startdate First local date to include, in 'dd.mm.yyyy' format.
#' @param enddate First local date to exclude, in 'dd.mm.yyyy' format.
#' @param language Export language. Use a locale tag such as "fr-FR" or "ja-JP", or a
#'   recorded system language name, for fixtures based on real Android or
#'   iPhone exports. "english" and "german" select the en-US and de-DE profiles.
#' @param time_format Clock format, "ampm" or "24h". Localized fixtures require an observed
#'   clock layout. The Bengali and Urdu iPhone exports used "ampm" under both
#'   phone clock settings.
#' @param os Parameter for the operating system setting of the exporting phone. Influences the structure of timestamps and WhatsApp System Messages.
#' @param path Existing directory in which to save the export, or NA to return it without writing a file. Defaults to getwd().
#' @param chatname File name without the .txt extension. If the file already
#'   exists in \code{path}, the function stops and leaves the file unchanged.
#' @param consent Optional single-line consent message. Pass the same text to
#'   \code{parse_chat(consent = ...)} to exercise consent filtering. Default is
#'   \code{NA}, which leaves consent messages out of the generated chat.
#' @param n_consent Number of distinct simulated chatters who post the consent
#'   message once each. Each post replaces an ordinary message. Defaults to 1,
#'   accepts 0 through \code{n_chatters}, and is ignored when \code{consent} is \code{NA}.
#' @param date_format Date layout to write in localized iPhone fixtures. NULL uses an observed
#'   layout for the requested language and clock. The nine choices, illustrated
#'   for August 19, 2026, are DF01 (8/19/26), DF02 (19/8/26), DF03 (8/19/2026),
#'   DF04 (19/08/2026), DF05 (19.08.2026), DF06 (19-08-2026), DF07 (2026/8/19),
#'   DF08 (2026.08.19), and DF09 (2026-08-19).
#' @param chat_type Use "group" for modern group exports with system notices
#'   observed for the requested platform and locale. NULL uses the one-to-one
#'   notice templates. Group examples use the
#'   exporting phone's point of view and default to three chatters.
#' @param tz Time zone of the simulated phone, from \code{OlsonNames()}.
#'   Defaults to \code{"Europe/Berlin"}. Use the same zone in \code{parse_chat()}.
#'   Generated timestamps skip local times that do not exist when clocks advance.
#' @export
#' @importFrom checkmate assert_choice assert_flag assert_int assert_string
#' @importFrom stats rlnorm rnorm
#' @return A character vector with one entry per generated message. When path is supplied, the function also writes the export to a .txt file.
#'
#' @examples
#' SimulatedChat <- create_chatlog(path = NA)
#' iphone <- create_chatlog(os = "ios", language = "fr-FR", time_format = "ampm",
#'                date_format = "DF09", media_excluded = FALSE, path = NA)
#' group <- create_chatlog(os = "android", language = "de-DE",
#'                         chat_type = "group", path = NA)
#
create_chatlog <- function(n_messages = 250,
                           n_chatters = 2,
                           n_emoji = 50,
                           n_diff_emoji = 20,
                           n_links = 20,
                           n_locations = 5,
                           n_smilies = 20,
                           n_diff_smilies = 15,
                           n_media = 10,
                           media_excluded = TRUE,
                           n_sdp = 3,
                           n_deleted = 5,
                           startdate = "01.01.2022",
                           enddate = "07.08.2025",
                           language = "german",
                           time_format = "24h",
                           os = "android",
                           path = getwd(),
                           chatname = "Simulated_WhatsR_chatlog",
                           consent = NA,
                           n_consent = 1,
                           date_format = NULL,
                           chat_type = NULL,
                           tz = "Europe/Berlin") {

  if (identical(chat_type, "group") && missing(n_chatters)) n_chatters <- 3L
  assert_int(n_messages, lower = 50, upper = 40000, tol = 0)
  assert_int(n_chatters, lower = 2, upper = 50, tol = 0)
  assert_int(n_emoji, lower = 0, upper = 80000, tol = 0)
  assert_int(n_diff_emoji, lower = as.integer(n_emoji > 0), tol = 0)
  assert_int(n_links, lower = 0, upper = 1000, tol = 0)
  assert_int(n_locations, lower = 0, upper = 1000, tol = 0)
  assert_int(n_smilies, lower = 0, upper = 80000, tol = 0)
  assert_int(n_diff_smilies, lower = as.integer(n_smilies > 0), tol = 0)
  assert_int(n_media, lower = 0, upper = 1000, tol = 0)
  assert_int(n_sdp, lower = 0, tol = 0)
  assert_int(n_deleted, lower = 0, upper = 1000, tol = 0)
  assert_flag(media_excluded)
  assert_string(language, min.chars = 1)
  assert_choice(time_format, c("24h", "ampm"))
  assert_choice(os, c("android", "ios"))
  assert_choice(tz, OlsonNames())
  if (!is.null(chat_type)) assert_choice(chat_type, "group")
  group <- identical(chat_type, "group")
  if (group && n_chatters < 3L) stop("Group fixtures require at least three chatters.", call. = FALSE)
  if (!is.null(date_format)) {
    if (os != "ios") stop("'date_format' is an iPhone setting.", call. = FALSE)
    assert_choice(date_format, names(ios_date_formats))
  }
  profile <- if (os == "ios") {
    ios_fixture_profile(language, time_format, media_excluded, date_format)
  } else {
    android_fixture_profile(language, time_format, media_excluded, n_media, n_locations)
  }

  if (length(consent) != 1L ||
      !(is.character(consent) || identical(consent, NA)) ||
      (!is.na(consent) && (!nzchar(consent) || consent != trimws(consent) ||
                          grepl("[\r\n]", consent)))) {
    stop("'consent' must be NA or a nonempty single line without surrounding whitespace.", call. = FALSE)
  }

  if (!is.numeric(n_consent) || length(n_consent) != 1L ||
      !is.finite(n_consent) || n_consent != floor(n_consent) ||
      n_consent < 0 || n_consent > n_chatters) {
    stop("'n_consent' must be a whole number from 0 through 'n_chatters'.", call. = FALSE)
  }

  parse_date <- function(value, argument) {
    if (is.character(value) && length(value) == 1L && !is.na(value) &&
        grepl("^[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}$", value)) {
      date <- as.Date(value, format = "%d.%m.%Y")
      if (!is.na(date)) {
        # If midnight is skipped, start at the first valid instant of the day.
        return(lubridate::force_tz(as.POSIXct(date, tz = "UTC"), tz,
                                   roll_dst = c("boundary", "pre")))
      }
    }
    stop(sprintf("'%s' must be a valid date in dd.mm.yyyy format.", argument), call. = FALSE)
  }

  sDate <- parse_date(startdate, "startdate")
  eDate <- parse_date(enddate, "enddate")
  if (sDate >= eDate) stop("'startdate' must be before 'enddate'.", call. = FALSE)

  if (!identical(path, NA)) assert_string(path, na.ok = TRUE, min.chars = 1)
  assert_string(chatname, min.chars = 1)
  if (!is.na(path)) {
    if (!dir.exists(path)) stop("'path' must be an existing directory or NA.", call. = FALSE)
    output_file <- file.path(path, paste0(chatname, ".txt"))
    if (!dir.exists(dirname(output_file))) {
      stop("'chatname' points to a directory that does not exist within the output path.", call. = FALSE)
    }
    if (file.exists(output_file)) {
      stop("File '", output_file, "' already exists. Choose a different 'chatname' or 'path'.", call. = FALSE)
    }
  }

  system_templates <- if (group) profile_pairs(profile$ObservedGroupSystem) else profile$system
  if (!nrow(system_templates)) stop("No observed notices for this locale.", call. = FALSE)
  template_style <- sub("^[^|]+[|]", "", system_templates[, 1L])
  system_templates[, 1L] <- sub("[|].*$", "", system_templates[, 1L])
  opening <- which(system_templates[, 1L] == "encryption")
  if (!length(opening)) stop("No observed encryption notice for this locale.", call. = FALSE)
  lead <- c(opening, setdiff(seq_len(nrow(system_templates)), opening))
  system_templates <- system_templates[lead, , drop = FALSE]
  template_style <- template_style[lead]
  fixture_count <- nrow(system_templates)
  example_messages <- utils::read.csv(
    system.file("extdata", "generator", "ExampleMessages.csv", package = "WhatsR",
                mustWork = TRUE),
    fileEncoding = "UTF-8", colClasses = "character"
  )$Message
  # Keep a sample that equals the requested consent text distinct from a consent post.
  same_as_consent <- example_messages %in% consent
  example_messages[same_as_consent] <- paste0(example_messages[same_as_consent], " ")
  consent_count <- if (is.na(consent)) 0L else n_consent
  ordinary_slots <- n_locations + n_sdp + n_media +
                    n_links + n_emoji + n_smilies + n_deleted + consent_count
  # Retain the existing buffer for small chats and enforce the full allocation.
  buffered_minimum <- 100 + n_locations + n_sdp + n_media + n_deleted +
                      max(n_links, n_emoji, n_smilies)
  min_messages <- max(buffered_minimum, fixture_count + length(example_messages) + ordinary_slots,
                      fixture_count + n_deleted + n_chatters)

  if (n_messages < min_messages) {
    stop(sprintf("'n_messages' must be at least %s to fit the fixtures and requested features.",
                 ceiling(min_messages)), call. = FALSE)
  }


  #### Importing data ####

  # Importing smilie dictionary
  smilies <- read.csv(system.file("extdata", "parser", "SmileyDictionary.csv", package = "WhatsR"),
    stringsAsFactors = FALSE
  )$smiley

  # Importing emoji dictionary
  EmojiDictionary <- read.csv(system.file("extdata", "parser", "EmojiDictionary.csv", package = "WhatsR"),
    header = TRUE,
    stringsAsFactors = FALSE,
    strip.white = FALSE,
    colClasses = "character",
    blank.lines.skip = TRUE
  )

  # Validate pool sizes against the bundled dictionaries before sampling.
  assert_int(n_diff_smilies, upper = length(smilies), tol = 0)
  assert_int(n_diff_emoji, upper = nrow(EmojiDictionary), tol = 0)
  smilies <- smilies[sample.int(length(smilies), n_diff_smilies)]
  emoji <- EmojiDictionary$R.native[sample.int(nrow(EmojiDictionary), n_diff_emoji)]


  # Importing names for simulated chat
  ExampleNames <- read.csv(system.file("extdata", "generator", "ExampleNames.csv", package = "WhatsR"),
    stringsAsFactors = F,
    fileEncoding = "UTF-8"
  )

  # importing list of example links
  Links <- read.csv(system.file("extdata", "generator", "ExampleLinks.csv", package = "WhatsR"),
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8"
  )


  #### Creating Timestamps ####

  duration <- as.numeric(difftime(eDate, sDate, units = "secs"))
  instants <- sDate + runif(n_messages, 0, duration)
  # The formatters use UTC as a neutral clock. Preserve local clock readings
  # and sort them because the export cannot distinguish a repeated hour.
  ts <- sort(lubridate::force_tz(instants, "UTC"))

  #### Formatting Timestamps ####

  if (os == "ios") {
    file_times <- strftime(ts, "%Y-%m-%d-%H-%M-%S", tz = "UTC")
    ts <- format_ios_fixture_times(ts, profile, time_format)
  } else if (group) {
    fixture_clock <- android_group_fixture_clock(ts, profile)
    ts <- format_android_fixture_times(fixture_clock$time, profile, fixture_clock$period)
  } else {
    ts <- format_android_fixture_times(ts, profile)
  }

  #### Creating names ####

  # create vector of chatter names
  chatter_names <- paste0(sample(ExampleNames$x, n_chatters), ": ")
  Names <- sample(chatter_names, n_messages, replace = TRUE)

  #### Creating Messages #####

  # creating empty message vector
  Messages <- rep(NA, n_messages)

  # importing lorem words
  Lorem <- readRDS(system.file("extdata", "generator", "LoremWords.rds", package = "WhatsR"))

  # Creating lorem ipsum WhatsApp messages
  for (i in seq_along(ts)) {

    # sample number of sentences
    sent_num <- sample(c(1, 1, 1, 1, 2, 2, 2, 3, 3, 4, 5), 1)

    # initializing empty vector
    sentences <- rep(NA, sent_num)

    for (j in 1:sent_num) {

      # sample words
      words <- sample(Lorem, round(abs(rnorm(1, 11, 20)) + 0.5, digits = 0))

      # form sentence
      sent <- paste(words, collapse = " ")

      # capitalizing first letter
      sent <- paste0(toupper(substr(sent, 1L, 1L)), substring(sent, 2L))

      # Adding End of sentence mark
      mark <- sample(c(".", "!", "?", "?!", "??", ""), 1)

      # pasting together
      sentences[j] <- paste(sent, mark, collapse = "", sep = "")
    }

    Messages[i] <- paste(sentences, collapse = " ")

  }


  ### Making messages realistic:

  ### Add linebreaks & non-breaking space characters

  # adapted from: https://statisticsglobe.com/insert-character-pattern-in-string-r
  fun_insert <- function(x, pos, insert) {
    gsub(
      paste0("^(.{", pos, "})(.*)$"),
      paste0("\\1", insert, "\\2"),
      x
    )
  }

  # inserting linebreaks and &nbsp into messages
  for (i in sample(c(1:n_messages), round(0.05 * n_messages, 0))) {
    Messages[i] <- fun_insert(Messages[i], pos = sample(c(1:20), 1), " \n \n ")
  }

  #### Adding System messages

  # Distribute notices throughout the generated transcript.
  sm_rows <- sample(seq.int(2L, n_messages), fixture_count - 1L)

  if (group) {
    # The export begins with encryption and creation before ordinary
    # messages. Use the same positions for styles and notice text.
    opening_slots <- which(system_templates[-1L, 1L] %in% c("create", "added_self", "multiple_added"))
    first_creation <- opening_slots[system_templates[opening_slots + 1L, 1L] == "create"][1L]
    first_addition <- setdiff(opening_slots, first_creation)[1L]
    opening_slots <- stats::na.omit(c(first_creation, first_addition))
    sm_rows <- replace(sm_rows, opening_slots, seq_along(opening_slots) + 1L)
    remaining <- setdiff(seq_along(sm_rows), opening_slots)
    available_slots <- seq.int(length(opening_slots) + 2L, n_messages)
    sm_rows[remaining] <- available_slots[sample.int(length(available_slots), length(remaining))]
  }

  fixtures <- system_templates[, 2L]
  chatters <- sub(": $", "", chatter_names)
  if (group) {
    notice_rows <- c(1L, sm_rows)
    authors <- sub(": $", "", Names[notice_rows])
    others <- vapply(authors, function(author) utils::head(setdiff(chatters, author), 2L), character(2L))
    fixtures <- stringi::stri_replace_all_fixed(fixtures, "{actor}", authors)
    fixtures <- stringi::stri_replace_all_fixed(fixtures, "{person}", others[1L, ])
    fixtures <- stringi::stri_replace_all_fixed(fixtures, "{other}", others[2L, ])
    fixtures <- stringi::stri_replace_all_fixed(
      fixtures, c("{group}", "{group_alt}", "{event}"),
      c("WhatsR Fixture Group", "WhatsR Fixture Group 2", "Fixture event"),
      vectorize_all = FALSE
    )
  } else {
    fixtures <- stringi::stri_replace_all_fixed(fixtures, c("{person}", "{event}"),
                                                c(chatters[2L], "Fixture event"), vectorize_all = FALSE)
  }
  if (!group && os == "android") {
    peer_timer <- system_templates[, 1L] %in% c("timer_on", "timer_off") &
      grepl("{person}", system_templates[, 2L], fixed = TRUE)
    authors <- sub(": $", "", Names[c(1L, sm_rows)[peer_timer]])
    fixtures[peer_timer] <- stringi::stri_replace_first_fixed(
      system_templates[peer_timer, 2L], "{person}", authors
    )
  }
  Messages[c(1L, sm_rows)] <- fixtures

  # creating a list of messages that are free for adding stuff to
  all_messages <- 2:n_messages
  free_messages <- all_messages[!all_messages %in% sm_rows]
  example_rows <- utils::head(free_messages, length(example_messages))
  Messages[example_rows] <- example_messages
  free_messages <- free_messages[!free_messages %in% example_rows]
  sample_rows <- function(rows, size) rows[sample.int(length(rows), size)]

  #### Adding Locations

  # creating latitude and longitude for location links
  locations <- paste(round(as.numeric(runif(n_locations, -0.005, 1.0049) + sample(-89:89, n_locations, replace = TRUE)), 8),
                     ",",
                     round(as.numeric(runif(n_locations, -0.005, 1.0049) + sample(-89:89, n_locations, replace = TRUE)), 8),
                     sep = ""
  )

  locations <- paste0(profile$location[1L], "https://maps.google.com/?q=", locations)
  location_rows <- sample_rows(free_messages, n_locations)

  # adding locations to messages
  for (i in location_rows) {
    Messages[i] <- sample(locations,1, replace = TRUE)
  }

  # updating free messages
  free_messages <- free_messages[!free_messages %in% location_rows]

  #### Add self-deleting photos

  # sample messages to replace with indicator for self-deleting photo
  sdp_rows <- sample_rows(free_messages, n_sdp)

  # replace message with empty string as indicator for a self-deleting photo
  for (i in sdp_rows) {
    Messages[i] <- ""
  }

  # updating free messages
  free_messages <- free_messages[!free_messages %in% sdp_rows]


  ## Add media files or exclusion indicators

  # sample messages to replace with indicator for self-deleting photo
  media_rows <- sample_rows(free_messages, n_media)

  if (length(media_rows)) {
    media <- sample(profile$media, length(media_rows), replace = TRUE)
    if (!media_excluded) {
      if (os == "ios") {
        extensions <- c(PHOTO = "jpg", VIDEO = "mp4", AUDIO = "opus", STICKER = "webp")
        kind <- sample(names(extensions), length(media_rows), replace = TRUE)
        files <- sprintf("%08d-%s-%s.%s", media_rows, kind, file_times[media_rows], extensions[kind])
      } else {
        extensions <- sample(c("jpg", "mp4", "opus", "pdf"), length(media_rows), replace = TRUE)
        files <- paste0("WhatsR-fixture-", seq_along(media_rows), ".", extensions)
      }
      media <- stringi::stri_replace_first_fixed(media, "{file}", files)
    }
    Messages[media_rows] <- media
  }

  # updating free messages
  free_messages <- free_messages[!free_messages %in% media_rows]

  #### Adding Links

  # sampling messages to add links to
  link_rows <- sample_rows(free_messages, n_links)

  # adding link(s) at end of message text
  for (i in link_rows) {
    Messages[i] <- paste(Messages[i], paste(sample(Links$x, sample(c(1:5), 1), replace = TRUE), collapse = " "), sep = " ")
  }

  # updating free messages
  free_messages <- free_messages[!free_messages %in% link_rows]


  #### Adding Emoji

  # sample messages to add emoji to
  emoji_rows <- sample_rows(free_messages, n_emoji)

  # adding emoji to end of message
  for (i in emoji_rows) {
    Messages[i] <- paste(Messages[i], paste(sample(emoji, sample(c(1:5), 1), replace = TRUE), collapse = " "), sep = " ")
  }

  # updating free messages
  free_messages <- free_messages[!free_messages %in% emoji_rows]


  #### Adding Smilies

  # sample messages to add smilies to
  smilie_rows <- sample_rows(free_messages, n_smilies)

  # Adding smilies at end of message
  for (i in smilie_rows) {
    Messages[i] <- paste(Messages[i], paste(sample(smilies, sample(c(1:5), 1), replace = TRUE), collapse = " "), sep = " ")
  }

  # updating free messages
  free_messages <- free_messages[!free_messages %in% smilie_rows]


  #### Adding deleted messages
  deleted_rows <- sample_rows(free_messages, n_deleted)

  # Adding smilies at end of message
  if (length(deleted_rows)) {
    deleted_kind <- if (group) "deleted_other" else "deleted"
    deleted_template <- fixtures[system_templates[, 1L] == deleted_kind]
    if (!length(deleted_template)) stop("No observed deleted-message template for this locale.", call. = FALSE)
    Messages[deleted_rows] <- deleted_template[1L]
  }

  # updating free messages
  free_messages <- free_messages[!free_messages %in% deleted_rows]


  # Use duplicate author assignments to give every selected chatter a user row.
  author_rows <- all_messages[!all_messages %in% c(sm_rows, deleted_rows)]
  missing_authors <- setdiff(chatter_names, Names[author_rows])
  if (length(missing_authors)) {
    duplicate_rows <- author_rows[duplicated(Names[author_rows])]
    Names[utils::head(duplicate_rows, length(missing_authors))] <- missing_authors
  }

  if (!is.na(consent) && n_consent > 0) {
    if (length(free_messages) < n_consent) {
      stop("Too few ordinary messages are available for consent. Increase 'n_messages' or reduce 'n_consent'.",
           call. = FALSE)
    }
    repeated_sender <- duplicated(Names[free_messages])
    consent_rows <- free_messages[!repeated_sender]
    if (length(consent_rows) < n_consent) {
      # Use spare ordinary rows for chatters who have no eligible row yet.
      extra_count <- n_consent - length(consent_rows)
      extra_rows <- utils::head(free_messages[repeated_sender], extra_count)
      Names[extra_rows] <- utils::head(setdiff(chatter_names, Names[consent_rows]), extra_count)
      consent_rows <- c(consent_rows, extra_rows)
    }
    Messages[consent_rows[seq_len(n_consent)]] <- consent
  }

  without_sender <- c(1L, sm_rows)[template_style == "whole"]
  if (os == "ios") {
    if (group) {
      Names[1L] <- "WhatsR Fixture Group: "
      Names[sm_rows[which(system_templates[-1L, 1L] == "added_self")[1L]]] <- "WhatsR Fixture Group: "
    }
    # iOS prefixes exported media records with the app's writing-direction mark.
    if (length(media_rows)) {
      ts[media_rows] <- paste0(substr(profile$media[1L], 1L, 1L), ts[media_rows])
      if (startsWith(profile$Locale, "zh-")) Names[media_rows] <- sub(" $", "", Names[media_rows])
    }
    Names[sdp_rows] <- sub(" $", "", Names[sdp_rows])
  }
  Names[without_sender] <- ""
  Messages <- paste0(ts, Names, Messages)

  # write simulated chat log to file
  if (!is.na(path)) {
    # Create exclusively in case another process wrote the file during generation.
    con <- file(output_file, open = "wxb")
    on.exit(close(con), add = TRUE)
    writeLines(enc2utf8(Messages), con, sep = if (os == "ios") "\r\n" else "\n", useBytes = TRUE)
  }

  # returning results
  return(Messages)
}
