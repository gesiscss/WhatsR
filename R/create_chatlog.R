#' @title Creating test data in the structure of 'WhatsApp' chat logs
#'
#' @description Creates a .txt file in the working directory that has the same structure as chat logs exported from 'WhatsApp'. Messages have a timestamp, sender name and message body
#' containing lorem ipsum, emoji, links, smilies, location, omitted media files, linebreaks, self-deleting photos, and WhatsApp System Messages. Timestamps are formatted according to specified phone operating system and
#' time format settings. WhatsApp System Messages are formatted according to specified phone operating system and language.
#' @param n_messages Total number of generated messages, including the system
#'   notice fixtures. The minimum depends on the requested user-message
#'   features and consent posts. The generator reserves all fixture rows before
#'   allocating those features.
#' @param n_chatters Number of distinct chatters with at least one generated user message.
#' @param n_emoji Number of user messages to which emoji are added.
#' @param n_diff_emoji Size of the emoji pool used to generate emoji messages. Can be 0 when no emoji messages are requested.
#' @param n_links Number of user messages to which links are added.
#' @param n_locations Number of location messages in localized fixtures. Historical fixture sets
#'   include a location notice even when this argument is zero.
#' @param n_smilies Number of user messages to which smilies are added.
#' @param n_diff_smilies Size of the smiley pool used to generate smiley messages. Can be 0 when no smiley messages are requested.
#' @param n_media Number of user messages with an attachment or an omitted-media indicator.
#' @param media_excluded Whether media files were excluded in simulated export or not. Default is TRUE.
#' @param n_sdp Number of user messages with a self-deleting photo indicator.
#' @param n_deleted Number of additional deleted-message notices.
#' @param startdate Earliest possible date for messages. Format is 'dd.mm.yyyy'. Timestamps for messages are created automatically between startdate and enddate. Input is interpreted as UTC
#' @param enddate Latest possible date for messages. Format is 'dd.mm.yyyy'. Timestamps for messages are created automatically between startdate and enddate. Input is interpreted as UTC
#' @param language Export language. Use a locale tag such as "fr-FR" or "ja-JP", or a
#'   recorded system language name, for fixtures based on real Android or
#'   iPhone exports. Lowercase "english" and "german" select the historical
#'   fixture sets unless `chat_type = "group"` or an iPhone date format is supplied.
#' @param time_format Clock format, "ampm" or "24h". Localized fixtures require an observed
#'   clock layout. The Bengali and Urdu iPhone exports used "ampm" under both
#'   phone clock settings.
#' @param os Parameter for the operating system setting of the exporting phone. Influences the structure of timestamps and WhatsApp System Messages.
#' @param path Existing directory in which to save the export, or NA to return it without writing a file. Defaults to getwd().
#' @param chatname Name for the created .txt file.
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
#'   observed for the requested platform and locale. NULL preserves the
#'   default fixture set for the selected language. Group examples use the
#'   exporting phone's point of view and default to three chatters.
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
                           chat_type = NULL) {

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
  if (!is.null(chat_type)) assert_choice(chat_type, "group")
  group <- identical(chat_type, "group")
  if (group && n_chatters < 3L) stop("Group fixtures require at least three chatters.", call. = FALSE)
  if (group && os == "android") language <- switch(language, english = "en-US", german = "de-DE", language)
  localized <- group || !language %in% c("german", "english") || !is.null(date_format)
  if (!is.null(date_format)) {
    if (os != "ios") stop("'date_format' is an iPhone setting.", call. = FALSE)
    assert_choice(date_format, names(ios_date_formats))
  }
  profile <- if (localized && os == "ios") {
    ios_fixture_profile(language, time_format, media_excluded, date_format)
  } else if (localized) {
    android_fixture_profile(language, time_format, media_excluded, n_media, n_locations)
  } else NULL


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
      if (!is.na(date)) return(as.POSIXct(date, tz = "UTC"))
    }
    stop(sprintf("'%s' must be a valid date in dd.mm.yyyy format.", argument), call. = FALSE)
  }

  sDate <- parse_date(startdate, "startdate")
  eDate <- parse_date(enddate, "enddate")
  if (sDate >= eDate) stop("'startdate' must be before 'enddate'.", call. = FALSE)

  if (!identical(path, NA)) assert_string(path, na.ok = TRUE, min.chars = 1)
  assert_string(chatname, min.chars = 1)
  if (!is.na(path) && !dir.exists(path)) {
    stop("'path' must be an existing directory or NA.", call. = FALSE)
  }
  if (!is.na(path) && !dir.exists(dirname(file.path(path, paste0(chatname, ".txt"))))) {
    stop("'chatname' points to a directory that does not exist within the output path.", call. = FALSE)
  }

  # Indices in the prepared templates after the attachment regex is removed.
  # Keep the existing fixture order and include the group-opening notice last.
  system_template_slots <- c(3L, 5:49, 2L)
  if (localized) {
    system_templates <- profile$system
    if (group) {
      rules <- profile_pairs(profile$ObservedGroupSystem)
      if (!nrow(rules)) stop("No observed group notices for this locale.", call. = FALSE)
      template_style <- sub("^.*[|]", "", rules[, 1L])
      rules[, 1L] <- sub("[|].*$", "", rules[, 1L])
      system_templates <- rules
    }
    opening <- which(system_templates[, 1L] == "encryption")
    if (!length(opening)) stop("No observed encryption notice for this locale.", call. = FALSE)
    system_templates <- system_templates[c(opening, setdiff(seq_len(nrow(system_templates)), opening)), , drop = FALSE]
    system_template_slots <- seq_len(nrow(system_templates) - 1L)
  }
  location_count <- if (localized) n_locations else max(n_locations - 1L, 0L)
  fixture_count <- 1L + length(system_template_slots)
  consent_count <- if (is.na(consent)) 0L else n_consent
  ordinary_slots <- location_count + n_sdp + n_media +
                    n_links + n_emoji + n_smilies + n_deleted + consent_count
  # Retain the existing buffer for small chats and enforce the full allocation.
  buffered_minimum <- 100 + n_locations + n_sdp + n_media + n_deleted +
                      max(n_links, n_emoji, n_smilies)
  min_messages <- max(buffered_minimum, fixture_count + ordinary_slots,
                      fixture_count + n_deleted + n_chatters)

  if (n_messages < min_messages) {
    stop(sprintf("'n_messages' must be at least %s to fit the system fixtures and requested features.",
                 ceiling(min_messages)), call. = FALSE)
  }


  #### Importing data ####

  # Importing smilie dictionary
  smilies <- read.csv(system.file("SmileyDictionary.csv", package = "WhatsR"),
    stringsAsFactors = F
  )[, 2]

  # Importing emoji dictionary
  EmojiDictionary <- read.csv(system.file("EmojiDictionary.csv", package = "WhatsR"),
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


  # Importing list of system messages
  WAStrings <- whatsapp_language_table()

  # Importing names for simulated chat
  ExampleNames <- read.csv(system.file("ExampleNames.csv", package = "WhatsR"),
    stringsAsFactors = F,
    fileEncoding = "UTF-8"
  )

  # subsetting WAstrings
  if (language == "english") {
    if (os == "android") {
      WAStrings <- WAStrings[3, 2:51]
    } else {
      WAStrings <- WAStrings[4, 2:51]
    }
  } else {
    if (os == "android") {
      WAStrings <- WAStrings[1, 2:51]
    } else {
      WAStrings <- WAStrings[2, 2:51]
    }
  }

  # importing list of example links
  Links <- read.csv(system.file("ExampleLinks.csv", package = "WhatsR"),
    stringsAsFactors = F
  )


  #### Creating Timestamps ####

  duration <- as.numeric(difftime(eDate, sDate, units = "secs"))
  ts <- sDate + sort(runif(n_messages, 0, duration))

  #### Formatting Timestamps ####

  if (localized) {
    if (os == "ios") {
      file_times <- strftime(ts, "%Y-%m-%d-%H-%M-%S", tz = "UTC")
      ts <- format_ios_fixture_times(ts, profile, time_format)
    } else {
      if (group) {
        fixture_clock <- android_group_fixture_clock(ts, profile)
        ts <- format_android_fixture_times(fixture_clock$time, profile, fixture_clock$period)
      } else {
        ts <- format_android_fixture_times(ts, profile)
      }
    }
  } else if (language == "german") {
    if (os == "android") {
      if (time_format == "24h") {
        # German, Android, 24h
        ts <- strftime(ts, format = "%d.%m.%y, %H:%M - ", tz = "UTC")
      } else {
        # German, Android, AMPM
        ts <- strftime(ts, format = "%d.%m.%y, %I:%M %p - ", tz = "UTC")

        # Fixing german translations for German, Android, AMPM
        ts <- {
          m <- gregexpr("AM|PM", ts)
          regmatches(ts, m) <- lapply(regmatches(ts, m), function(x)
            sapply(x, function(y)
              sample(if (y == "AM") c("morgens", "vorm.", "nachts")
                     else           c("nachm.", "abends", "mittags"), 1)
            )
          )
          ts
        }
      }
    } else {
      if (time_format == "24h") {
        # German, IOS,  24h
        ts <- strftime(ts, format = "[%d.%m.%y, %H:%M:%S] ", tz = "UTC")
      } else {
        # German, IOS, AMPM
        ts <- strftime(ts, format = "[%m/%d/%y, %I:%M:%S %p] ", tz = "UTC")
      }
    }
  } else {
    if (os == "android") {
      if (time_format == "24h") {
        # English, Android, 24h
        ts <- strftime(ts, format = "%m/%d/%y, %H:%M - ", tz = "UTC")
      } else {
        # English, Android, AMPM
        ts <- strftime(ts, format = "%m/%d/%y, %I:%M %p - ", tz = "UTC")
      }
    } else {
      if (time_format == "24h") {
        # English, IOS, 24h
        ts <- strftime(ts, format = "[%m/%d/%y, %H:%M:%S] ", tz = "UTC")
      } else {
        # English, IOS, AMPM
        ts <- strftime(ts, format = "[%m/%d/%y, %I:%M:%S %p] ", tz = "UTC")
      }
    }
  }

  #### Creating names ####

  # create vector of chatter names
  chatter_names <- paste0(sample(ExampleNames$x, n_chatters), ": ")
  Names <- sample(chatter_names, n_messages, replace = TRUE)

  #### Creating Messages #####

  # creating empty message vector
  Messages <- rep(NA, n_messages)

  # importing lorem words
  Lorem <- readRDS(system.file("LoremWords.rds", package = "WhatsR"))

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
      letters <- strsplit(sent, "")[[1]]
      sent <- paste(c(toupper(letters[1]), letters[2:length(letters)]), collapse = "")

      # Adding End of sentence mark
      mark <- sample(c(".", "!", "?", "?!", "??", " "), 1)

      # pasting together
      sentences[j] <- paste(sent, mark, collapse = "", sep = "")
    }

    Messages[i] <- paste(sentences, sep = " ", collapse = "")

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

  # sample messages to replace with WhatsApp system messages
  # Ensuring that system messages are within the first 200 messages
  # so that they are picked up reliably by the excerpt in parse_chat()
  sm_rows <- sample(seq.int(2L, min(n_messages, 200L)), length(system_template_slots))

  if (group) {
    # The export begins with encryption and creation before ordinary
    # messages. Use the same positions for styles and notice text.
    opening_slots <- which(system_templates[-1L, 1L] %in% c("create", "added_self", "multiple_added"))
    first_creation <- opening_slots[system_templates[opening_slots + 1L, 1L] == "create"][1L]
    first_addition <- setdiff(opening_slots, first_creation)[1L]
    opening_slots <- stats::na.omit(c(first_creation, first_addition))
    sm_rows <- replace(sm_rows, opening_slots, seq_along(opening_slots) + 1L)
    remaining <- setdiff(seq_along(sm_rows), opening_slots)
    available_slots <- seq.int(length(opening_slots) + 2L, min(n_messages, 200L))
    sm_rows[remaining] <- available_slots[sample.int(length(available_slots), length(remaining))]
  }

  if (localized) {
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
  }

  # transpose WAStrings for easier handling
  if (!localized) WAStrings <- t(WAStrings)

  # Create system messages from RegExes built to detect them and insert them
  # according to specified language and operating system

  if (!localized && language == "german") {

    if (os == "android") {

      # GERMAN, Android

      # replacing regex strings
      WAStrings <- gsub("$", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("^", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("(.)*?", "Bob", WAStrings, fixed = TRUE)
      WAStrings <- gsub("\\", "", WAStrings, fixed = TRUE)

      # deleting/replacing unnecessary parts
      WAStrings[6] <- "Standort: https://maps.google.com/?q=-37.46874211,-23.82071615"
      WAStrings <- WAStrings[-c(4)]
      WAStrings[20] <- "+ 49 000 000 hat zu 004900000000 gewechselt."
      WAStrings[3] <- "2 Kontakte.vcf (Datei angeh\u0061\u0308ngt)"

      # selecting multi-option system messages
      WAStrings[1] <- gsub("(","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- gsub(")","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- sample(unlist(strsplit(WAStrings[1],"|",fixed = TRUE)),1)
      if (WAStrings[1] == "Nachrichten und Anrufe sind Ende-zu-Ende-verschl\u00FCsselt. Nur Personen in diesem Chat k\u00F6nnen sie lesen, anh\u00F6ren oder teilen. Mehru00A0erfahren") {WAStrings[1] <- "Nachrichten und Anrufe sind Ende-zu-Ende-verschl\u00FCsselt. Nur Personen in diesem Chat k\u00F6nnen sie lesen, anh\u00F6ren oder teilen. Mehr\u00A0erfahren"}
      Messages[1] <- WAStrings[1]

      WAStrings[2] <- gsub("(","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- gsub(")","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- sample(unlist(strsplit(WAStrings[2],"|",fixed = TRUE)),1)

      WAStrings[21] <- gsub("(","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- gsub(")","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- sample(unlist(strsplit(WAStrings[21],"|",fixed = TRUE)),1)

      WAStrings[c(4)] <- sample(c("<Medien ausgeschlossen>","<Videonachricht weggelassen>"),1)

      WAStrings[7] <- gsub("(","",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- gsub(")","",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- gsub("\".*?\"","Bockwurst",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- sample(unlist(strsplit(WAStrings[7],"|", fixed = TRUE)),1)

      WAStrings[9] <- gsub("?s*","",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("(.+?)","\u201EBockwurst\u201C",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub('["\u201E\u201C\u201D](.*?)["\u201E\u201C\u201D]', "\u201EBockwurst\u201C", WAStrings[9], fixed = TRUE)

      WAStrings[11] <- gsub("?s*","",WAStrings[11],fixed = TRUE)

      WAStrings[31] <- gsub(".*","Bob",WAStrings[31],fixed = TRUE)

      WAStrings[32] <- gsub(".*:?","Beschriebender Text",WAStrings[32],fixed = TRUE)
      WAStrings[32] <- gsub(".*","123456",WAStrings[32],fixed = TRUE)

      WAStrings[33] <-  gsub(".+?","7 Tage",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub("(?:","",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub(")?","",WAStrings[33],fixed = TRUE)

      WAStrings[37] <-  gsub("s+"," ",WAStrings[37],fixed = TRUE)
      WAStrings[37] <-  gsub("start_newline","\n",WAStrings[37],fixed = TRUE)

      WAStrings[38] <-  gsub("s+"," ",WAStrings[38],fixed = TRUE)
      WAStrings[38] <-  gsub("start_newline","\n",WAStrings[38],fixed = TRUE)

      WAStrings[43] <-  gsub("(?:","",WAStrings[43],fixed = TRUE)
      WAStrings[43] <-  gsub(")?","",WAStrings[43],fixed = TRUE)

      WAStrings[44] <- gsub(".*?","Bob",WAStrings[44],fixed = TRUE)

      WAStrings[45] <- gsub(".*","Bob",WAStrings[45],fixed = TRUE)

      WAStrings[46] <- gsub(".*?","Bob",WAStrings[46],fixed = TRUE)
      WAStrings[46] <- gsub("\u201E.*?\u201C","\u201EGruppennamne\u201C",WAStrings[46],fixed = TRUE)

      WAStrings[49] <- gsub(".*","Bob",WAStrings[49],fixed = TRUE)


    } else {

      # GERMAN, IOS

      # replacing regex strings
      WAStrings <- gsub("$", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("^", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("(.)*?", "Bob", WAStrings, fixed = TRUE)
      WAStrings <- gsub("\\.", ".", WAStrings, fixed = TRUE)

      # deleting/replacing unnecessary parts
      WAStrings[6] <- "Standort: https://maps.google.com/?q=-37.46874211,-23.82071615"
      WAStrings[3] <- "<Anhang: 3 Filename.vcf>"
      WAStrings[21] <- "+ 49 000 000 hat zu 004900000000 gewechselt."
      WAStrings <- WAStrings[-c(4)]

      # selecting multi-option system messages
      WAStrings[1] <- gsub("(","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- gsub(")","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- sample(unlist(strsplit(WAStrings[1],"|",fixed = TRUE)),1)
      Messages[1] <- WAStrings[1]

      WAStrings[2] <- gsub("(","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- gsub(")","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- sample(unlist(strsplit(WAStrings[2],"|",fixed = TRUE)),1)

      WAStrings[c(4)] <- sample(c(paste(c("Bild","Audio","Video","Videonachricht","GIF","Sticker"),"weggelassen"),"Kontaktkarte ausgelassen"),1)

      WAStrings[7] <- gsub("(","",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- gsub(")","",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- gsub(".*?","Gruppenname",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- sample(unlist(strsplit(WAStrings[7],"|", fixed = TRUE)),1)

      WAStrings[9] <- gsub("?\\s*","",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("(.+?)",' "Bockwurst" ',WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("(.+?)","Bob",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub(" \u201EBockwurst\u201C .","\u201EBockwurst\u201C.",WAStrings[9],fixed = TRUE)

      WAStrings[11] <- gsub("?\\s*","",WAStrings[11],fixed = TRUE)

      WAStrings[21] <- gsub("(","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- gsub(")","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- sample(unlist(strsplit(WAStrings[21],"|",fixed = TRUE)),1)

      WAStrings[22] <- gsub("(","",WAStrings[22],fixed = TRUE)
      WAStrings[22] <- gsub(")","",WAStrings[22],fixed = TRUE)
      WAStrings[22] <- sample(unlist(strsplit(WAStrings[22],"|",fixed = TRUE)),1)

      WAStrings[27] <- paste0("Sprachanruf. ", sample(1:9999, 1, replace = TRUE), ".", sample(c("Sek", "Min", "Std"), 1, replace = TRUE), ".")

      WAStrings[28] <- paste0("Videoanruf. ", sample(1:9999, 1, replace = TRUE), ".", sample(c("Sek", "Min", "Std"), 1, replace = TRUE), ".")

      WAStrings[29] <- gsub("\\s"," ",WAStrings[29],fixed = TRUE)

      WAStrings[30] <- gsub("\\s"," ",WAStrings[30],fixed = TRUE)

      WAStrings[31] <- gsub(".*", "Bob", WAStrings[31] , fixed = TRUE)

      WAStrings[32] <- gsub(".*:","Beschriebender Text:",WAStrings[32],fixed = TRUE)
      WAStrings[32] <- gsub(".*","123456",WAStrings[32],fixed = TRUE)

      WAStrings[33] <-  gsub("\\s+"," ",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub("\\s*"," ",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub(" .+ "," 7 Tage ",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub(".+ ","Bob ",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub("(?:","",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub(")?","",WAStrings[33],fixed = TRUE)

      WAStrings[37] <- "Meta\u00A0AI ist ein optionaler Dienst von Meta, der KI-Modelle verwendet, um Antworten bereitzustellen. Teile keine Informationen, insbesondere nicht zu sensiblen Themen, \u00FCber Dritte oder dich selbst, von denen du nicht m\u00F6chtest, dass die KI sie speichert und verwendet. Meta teilt Informationen mit ausgew\u00E4hlten Partnern, damit Meta\u00A0AI relevante Antworten liefern kann. Deine Interaktionen mit KIs werden nicht verwendet, um die KI bei Meta zu verbessern. Erfahre mehr \u00FCber die Meta-Datenschutzrichtlinie und deine Rechte.\n\nDeine Nutzung von WhatsApp unterliegt der Datenschutzrichtlinie von WhatsApp. Durch die Nutzung von Meta\u00A0AI stimmst du den KI-Nutzungsbedingungen von Meta zu. *Nutzungsbedingungen und Richtlinien ansehen*"

      WAStrings[38] <- "Nur Nachrichten, die @Meta AI erw\u00E4hnen oder die Personen mit Meta AI teilen, k\u00F6nnen von Meta gelesen werden. Meta kann keine anderen Nachrichten in diesem Chat lesen, da deine pers\u00F6nlichen Nachrichten Ende-zu-Ende-verschl\u00FCsselt bleiben.\n\nNachrichten werden von einer KI generiert. Einige k\u00F6nnen falsch oder unangemessen sein."

      WAStrings[39] <-  gsub(" .*? "," 7 Tage ",WAStrings[39],fixed = TRUE)
      WAStrings[39] <-  gsub(".*? ","Bob ",WAStrings[39],fixed = TRUE)
      WAStrings[39] <-  gsub("(?:","",WAStrings[39],fixed = TRUE)
      WAStrings[39] <-  gsub(")?","",WAStrings[39],fixed = TRUE)

      WAStrings[40] <- gsub(".*?","Bob",WAStrings[40],fixed = TRUE)
      WAStrings[40] <-  gsub("(?:","",WAStrings[40],fixed = TRUE)
      WAStrings[40] <-  gsub(")?","",WAStrings[40],fixed = TRUE)

      WAStrings[41] <- gsub(".+?","Bob",WAStrings[41],fixed = TRUE)

      WAStrings[42] <- gsub(".*?","Bob",WAStrings[42],fixed = TRUE)

      WAStrings[43] <-  gsub("(?:","",WAStrings[43],fixed = TRUE)
      WAStrings[43] <-  gsub(")?","",WAStrings[43],fixed = TRUE)
      WAStrings[43] <-  gsub(".*?","Bob",WAStrings[43],fixed = TRUE)
      WAStrings[43] <-  gsub("\\*","*",WAStrings[43],fixed = TRUE)

      WAStrings[44] <- gsub(".*?","Bob",WAStrings[44],fixed = TRUE)

      WAStrings[45] <- gsub(".*","Bob",WAStrings[45],fixed = TRUE)

      WAStrings[46] <- gsub(".*?","Bob",WAStrings[46],fixed = TRUE)
      WAStrings[46] <- gsub("\u201E.*?\u201C","\u201EGruppennamne\u201C",WAStrings[46],fixed = TRUE)

      WAStrings[49] <- gsub(".*","Bob",WAStrings[49],fixed = TRUE)

    }

  } else if (!localized && language == "english") {

    if (os == "android") {

      # ENGLISH, ANDROID

      # replacing regex strings
      WAStrings <- gsub("$", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("^", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("(.)*?", "Bob", WAStrings, fixed = TRUE)
      WAStrings <- gsub("\\", "", WAStrings, fixed = TRUE)

      # deleting/replacing unnecessary parts
      WAStrings[6] <- "location: https://maps.google.com/?q=-37.46874211,-23.82071615"
      WAStrings <- WAStrings[-c(4)]
      WAStrings[3] <- "3 Filename.vcf (file attached)"
      WAStrings[20] <- "+ 49 000 000 changed to 004900000000."

      # selecting multi-option system messages
      WAStrings[1] <- gsub("(","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- gsub(")","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- sample(unlist(strsplit(WAStrings[1],"|",fixed = TRUE)),1)
      Messages[1] <- WAStrings[1]

      WAStrings[2] <- gsub("(","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- gsub(")","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- sample(unlist(strsplit(WAStrings[2],"|",fixed = TRUE)),1)

      WAStrings[21] <- gsub("(","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- gsub(")","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- sample(unlist(strsplit(WAStrings[21],"|",fixed = TRUE)),1)

      WAStrings[c(4)] <- sample(c("<Media omitted>","<Video message omitted>"),1)

      WAStrings[7] <- gsub(".*?","Bockwurst",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- sample(unlist(strsplit(WAStrings[7],"|", fixed = TRUE)),1)

      # TODO: Fix this so it's properly replaced
      WAStrings[9] <- gsub("?s*","",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub(" (.+?) "," \u201EBockwurst\u201C ",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("[\"\\u201E\\u201C\\u201D](.*?)[\"\\u201E\\u201C\\u201D]","\u201EBockwurst\u201C",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("(.+?) ","Bob ",WAStrings[9], fixed = TRUE)
      WAStrings[9] <- gsub(paste0('["', "\u201E\u201C\u201D", '](.*?)["', "\u201E\u201C\u201D", ']'),"\u201EBockwurst\u201C", WAStrings[9], fixed=TRUE)

      WAStrings[11] <- gsub("?s*","",WAStrings[11],fixed = TRUE)

      WAStrings[31] <- gsub(".*","Bob",WAStrings[31],fixed = TRUE)

      WAStrings[32] <- gsub(".*:?","Descriptive Text:",WAStrings[32],fixed = TRUE)
      WAStrings[32] <- gsub(".*","123456",WAStrings[32],fixed = TRUE)

      WAStrings[33] <-  gsub(".*?","7 days",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub("(?:","",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub(")?","",WAStrings[33],fixed = TRUE)

      WAStrings[37] <-  gsub("start_newline","\n",WAStrings[37],fixed = TRUE)

      WAStrings[38] <-  gsub("start_newline","\n",WAStrings[38],fixed = TRUE)

      WAStrings[39] <-  gsub("(?:","",WAStrings[39],fixed = TRUE)
      WAStrings[39] <-  gsub(")?","",WAStrings[39],fixed = TRUE)

      WAStrings[40] <-  gsub("(?:","",WAStrings[40],fixed = TRUE)
      WAStrings[40] <-  gsub(")?","",WAStrings[40],fixed = TRUE)

      WAStrings[43] <-  gsub("(?:","",WAStrings[43],fixed = TRUE)
      WAStrings[43] <-  gsub(")?","",WAStrings[43],fixed = TRUE)

      WAStrings[44] <- gsub(".*?","Bob",WAStrings[44],fixed = TRUE)

      WAStrings[45] <- gsub(".*?","Bob",WAStrings[45],fixed = TRUE)

      WAStrings[49] <- gsub(".*?","Bob",WAStrings[49],fixed = TRUE)


    } else {

      # ENGLISH, IOS

      # replacing regex strings
      WAStrings <- gsub("$", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("^", "", WAStrings, fixed = TRUE)
      WAStrings <- gsub("(.)*?", "Bob", WAStrings, fixed = TRUE)
      WAStrings <- gsub("\\.", ".", WAStrings, fixed = TRUE)

      # deleting/replacing unnecessary parts
      WAStrings[6] <- "Location: https://maps.google.com/?q=-37.46874211,-23.82071615"
      WAStrings[3] <- "<attached: 3 Filename.vcf>"
      WAStrings[21] <- "+ 49 000 000 changed to 004900000000."
      WAStrings <- WAStrings[-c(4)]

      # selecting multi-option system messages
      WAStrings[1] <- gsub("(","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- gsub(")","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- sample(unlist(strsplit(WAStrings[1],"|",fixed = TRUE)),1)
      WAStrings[1] <- gsub("?","",WAStrings[1],fixed = TRUE)
      WAStrings[1] <- gsub(":","",WAStrings[1],fixed = TRUE)
      Messages[1] <- WAStrings[1]

      WAStrings[2] <- gsub("(","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- gsub(")","",WAStrings[2],fixed = TRUE)
      WAStrings[2] <- sample(unlist(strsplit(WAStrings[2],"|",fixed = TRUE)),1)

      WAStrings[c(4)] <- sample(c(paste(c("image","audio","video","video message","GIF","sticker"),"omitted"),"Contact card omitted"),1)

      WAStrings[7] <- gsub("(","",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- gsub(")","",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- gsub(".*?","Gruppenname",WAStrings[7],fixed = TRUE)
      WAStrings[7] <- sample(unlist(strsplit(WAStrings[7],"|", fixed = TRUE)),1)


      WAStrings[9] <- gsub("?s*","",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("(.+?)",'Bob',WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("(.*?)"," \u201EBockwurst\u201C ",WAStrings[9],fixed = TRUE)
      WAStrings[9] <- gsub("  \u201EBockwurst\u201C ."," \u201EBockwurst\u201C.",WAStrings[9],fixed = TRUE)

      WAStrings[11] <- gsub("?\\s*","",WAStrings[11],fixed = TRUE)

      WAStrings[21] <- gsub("(","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- gsub(")","",WAStrings[21],fixed = TRUE)
      WAStrings[21] <- sample(unlist(strsplit(WAStrings[21],"|",fixed = TRUE)),1)

      WAStrings[27] <- paste0("Voice call. ", sample(1:9999, 1, replace = TRUE), " ", sample(c("sec", "min", "hrs"), 1, replace = TRUE), ".")

      WAStrings[28] <- paste0("Video call. ", sample(1:9999, 1, replace = TRUE), " ", sample(c("sec", "min", "hrs"), 1, replace = TRUE), ".")

      WAStrings[29] <- gsub("\\s"," ",WAStrings[29], fixed = TRUE)

      WAStrings[30] <- gsub("\\s"," ",WAStrings[30],fixed = TRUE)

      WAStrings[31] <- gsub(".*", "Bob", WAStrings[31] , fixed = TRUE)

      WAStrings[32] <- gsub(".*:","Descriptive text:",WAStrings[32],fixed = TRUE)
      WAStrings[32] <- gsub(".*","123456",WAStrings[32],fixed = TRUE)

      WAStrings[33] <-  gsub(" .*? "," 7 days ",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub(".*? ","Bob ",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub("(?:","",WAStrings[33],fixed = TRUE)
      WAStrings[33] <-  gsub(")?","",WAStrings[33],fixed = TRUE)

      WAStrings[37] <-  gsub("\\s+"," ",WAStrings[37],fixed = TRUE)
      # The English iOS fixture contains the original paragraph break.
      WAStrings[37] <- sub("(?: start_newline start_newline |\\h*)",
                           " start_newline start_newline ", WAStrings[37], fixed = TRUE)
      WAStrings[37] <-  gsub("start_newline","\n",WAStrings[37],fixed = TRUE)

      WAStrings[38] <- "Only messages that mention or people share with @Meta AI can be read by Meta. Meta can\u2019t read any other messages in this chat, as your personal messages remain end-to-end encrypted.Messages are generated by AI. Some may be inaccurate or inappropriate."


      WAStrings[39] <-  gsub(" .*? "," 7 days ",WAStrings[39],fixed = TRUE)
      WAStrings[39] <-  gsub(".*? ","Bob ",WAStrings[39],fixed = TRUE)
      WAStrings[39] <-  gsub("(?:","",WAStrings[39],fixed = TRUE)
      WAStrings[39] <-  gsub(")?","",WAStrings[39],fixed = TRUE)

      WAStrings[40] <- gsub(".*?","Bob",WAStrings[40],fixed = TRUE)
      WAStrings[40] <-  gsub("(?:","",WAStrings[40],fixed = TRUE)
      WAStrings[40] <-  gsub(")?","",WAStrings[40],fixed = TRUE)

      WAStrings[41] <- gsub(".*?","Bob",WAStrings[41],fixed = TRUE)

      WAStrings[42] <- gsub(".*?","Bob",WAStrings[42],fixed = TRUE)

      WAStrings[43] <-  gsub("(?:","",WAStrings[43],fixed = TRUE)
      WAStrings[43] <-  gsub(")?","",WAStrings[43],fixed = TRUE)
      WAStrings[43] <-  gsub(".*?","Bob",WAStrings[43],fixed = TRUE)

      WAStrings[44] <- gsub(".*?","Bob",WAStrings[44],fixed = TRUE)

      WAStrings[45] <- gsub(".*?","Bob",WAStrings[45],fixed = TRUE)

      WAStrings[49] <- gsub(".*?","Bob",WAStrings[49],fixed = TRUE)

    }
  }

  if (!localized && language == "german") {
    WAStrings[7] <- sub('Gruppe Bockwurst', 'Gruppe "Bockwurst"', WAStrings[7], fixed = TRUE)
    WAStrings[c(13, 15)] <- sub("\\.\\?$", ".", WAStrings[c(13, 15)])
    WAStrings[c(47, 48)] <- gsub("\\*", "*", WAStrings[c(47, 48)], fixed = TRUE)
  }
  if (!localized && language == "english" && os == "ios") {
    WAStrings[27:28] <- sub("\\.$", "", WAStrings[27:28])
    WAStrings[37] <- gsub("\\*", "*", WAStrings[37], fixed = TRUE)
  }
  if (!localized) Messages[sm_rows] <- WAStrings[system_template_slots]

  # creating a list of messages that are free for adding stuff to
  all_messages <- 2:n_messages
  free_messages <- all_messages[!all_messages %in% sm_rows]
  sample_rows <- function(rows, size) rows[sample.int(length(rows), size)]

  #### Adding Locations

  # creating latitude and longitude for location links
  locations <- paste(round(as.numeric(runif(n_locations, -0.005, 1.0049) + sample(-89:89, n_locations, replace = TRUE)), 8),
                     ",",
                     round(as.numeric(runif(n_locations, -0.005, 1.0049) + sample(-89:89, n_locations, replace = TRUE)), 8),
                     sep = ""
  )

  # creating location links
  if (localized) {
    locations <- paste0(profile$location[1L], "https://maps.google.com/?q=", locations)
  } else if (os == "android") {

    if (language == "english") {
      locations <- paste("location: https://maps.google.com/?q=", locations, sep = "")
    } else {
      locations <- paste("Standort: https://maps.google.com/?q=", locations, sep = "")
    }

  } else {

    if (language == "english") {
      locations <- paste("Location: https://maps.google.com/?q=", locations, sep = "")
    } else {
      locations <- paste("Standort: https://maps.google.com/?q=", locations, sep = "")
    }
  }

  # sampling messages to add locations to
  location_rows <- sample_rows(free_messages, location_count)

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

  if (localized) {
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
  } else if (media_excluded == TRUE) {

    if (os == "android") {

      if (language == "english") {

        # replacing free messages with omittance indicator
        for (i in media_rows) {
          Messages[i] <-  sample(c("<Media omitted>","<Video message omitted>"),1)
        }

      } else {

        # replacing free messages with omittance indicator
        for (i in media_rows) {
          Messages[i] <-  sample(c("<Medien ausgeschlossen>","<Videonachricht weggelassen>"),1)
        }

      }

    } else {

      if (language == "english") {

        # replacing free messages with omittance indicator
        for (i in media_rows) {
          Messages[i] <-  sample(c(paste(c("image","audio","video","video message","GIF","sticker"),"omitted"),"contact card omitted"),1)
        }

      } else {

        # replacing free messages with omittance indicator
        for (i in media_rows) {
          Messages[i] <-  sample(c(paste(c("Bild","Audio","Video","Videonachricht","GIF","Sticker"),"weggelassen"),"Kontaktkarte ausgelassen"),1)
        }

      }

    }

  } else {

    # defining media files
    media_files <- c("PTT-20231224-WA0000.opus",
                     "IMG-20231224-WA0001.jpg",
                     "VID-20231227-WA0002.mp4",
                     "DOC-20240108-WA0007.zip",
                     "DOC-20240108-WA0007.pdf",
                     "DOC-20240108-WA0007.docx")

    # building messages in OS and language specific way
    if (language == "german") {
      if (os == "android") {
        media_files <- paste(media_files, "(Datei angeh\u00E4ngt)")
      } else {
        media_files <- paste("<Anhang: ",media_files, ">", sep = "")
      }
    } else {
      if (os == "android") {
        media_files <- paste(media_files, "(file attached)")
      } else {
        media_files <- paste("<attached: ",media_files, ">", sep = "")
      }
    }
    # replacing messages with media files
    for (i in media_rows) {
      Messages[i] <-  sample(media_files,1)
    }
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
  if (localized && length(deleted_rows)) {
    deleted_kind <- if (group) "deleted_other" else "deleted"
    deleted_template <- fixtures[system_templates[, 1L] == deleted_kind]
    if (!length(deleted_template)) stop("No observed deleted-message template for this locale.", call. = FALSE)
    Messages[deleted_rows] <- deleted_template[1L]
  } else if (!localized) {
    Messages[deleted_rows] <- WAStrings[21]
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

  # Opening notices have no author. Android also omits authors on these
  # existing fixtures, whose positions refer to system_template_slots.
  without_sender <- c(1L, sm_rows[length(system_template_slots)])
  if (group) {
    without_sender <- c(1L, sm_rows)[template_style == "whole"]
    if (os == "ios") {
      Names[1L] <- "WhatsR Fixture Group: "
      Names[sm_rows[which(system_templates[-1L, 1L] == "added_self")[1L]]] <- "WhatsR Fixture Group: "
    }
  } else if (localized) {
    attributed <- system_templates[-1L, 1L] %in% c("timer_on", "timer_off", "deleted")
    without_sender <- c(1L, sm_rows[!attributed])
  } else if (os == "android") {
    without_sender <- c(without_sender, sm_rows[c(5:13, 17, 19, 27, 28, 30, 33:46)])
  }
  if (localized && os == "ios") {
    without_sender <- integer()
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
    con <- file(file.path(path, paste0(chatname, ".txt")), open = "wb")
    on.exit(close(con), add = TRUE)
    writeLines(enc2utf8(Messages), con, sep = if (localized && os == "ios") "\r\n" else "\n", useBytes = TRUE)
  }

  # returning results
  return(Messages)
}
