#' @title Parsing exported 'WhatsApp' chat logs as a dataframe
#'
#' @description Creates a data frame from an exported 'WhatsApp' chat log containing one row per message. Some columns
#' are saved as lists using the I() function so that multiple elements can be stored per message while still maintaining
#' the general structure of one row per message. These columns should be treated as lists or unlisted first.
#' @param path A path to an exported .txt transcript, a .zip archive, or a folder
#'   containing one export. In a folder, the parser uses a single recognizable
#'   top-level .txt transcript, or a single .zip if no transcript is found.
#'   If several files qualify, pass the desired file path.
#' @param os Operating system of the phone the chat was exported from. Default "auto" tries to automatically detect the OS. Also supports "android" or "ios".
#' @param language Export language. The default, "auto", uses messages throughout the transcript to identify
#'   WhatsApp language markers. Both platforms accept locale tags such as "fr-FR"
#'   or "ja-JP", recorded system language names, "german", and "english". The
#'   localized one-to-one and group notice and attachment rules come from real exports.
#'   Several language settings can produce identical text. In that case
#'   the language attribute remains "auto" unless a language was supplied.
#' @param anonymize TRUE results in the vector of sender names being anonymized and columns containing personal identifiable information to be deleted or restricted, FALSE displays the actual names and all content, "add" adds
#' anonymized columns to the full info columns. With TRUE, URL contains only bare
#' domain names. With "add", URL_anon contains only bare domain names and URL
#' retains the original links. Links without a domain are recorded as NA in the
#' anonymized column. Do not blindly trust this and always double check.
#' @details Export timestamps usually contain the phone's local clock time without
#'   a time zone. WhatsR stores these clock readings in UTC without converting
#'   them from the phone's time zone.
#' @param consent String containing a consent message. Only chatters who posted this exact message are retained. WhatsApp System Messages are retained and do not count as consent. If no rows remain,
#'   returns a data frame with zero rows. Default is NA, which keeps all messages.
#' @param emoji_dictionary Dictionary for emoji matching. Can use a version included in this package when set to "internal" or
#' an updated data frame created by \code{\link[WhatsR]{download_emoji}} passed as a character string containing the path to the file.
#' @param smilie_dictionary Value "emoticons" uses \code{\link[qdapRegex]{ex_emoticon}} to extract smilies, "wikipedia" uses a more inclusive custom list
#' of smilies containing all mentions from https://de.wiktionary.org/w/index.php?title=Verzeichnis:International/Smileys
#' and manually added ones.
#' @param rpnl Replace newline. A character string for replacing line breaks within messages for the parsed message for better readability. Default is " start_newline ".
#' @param verbose Prints progress messages for parse_chat() to the console if TRUE, default is FALSE.
#' @param date_order Order of numeric dates for the entire export. "auto" uses unambiguous
#'   dates, including four-digit year-first iPhone dates, and uses an observed
#'   Android locale format when available. Ambiguous iPhone dates warn once and
#'   default to day/month/year. The iPhone system language alone cannot distinguish
#'   December 6 from June 12. Supply "mdy", "dmy", or "ymd" when the order is known.
#'   An explicit order must be valid for every timestamp.
#' @importFrom qdapRegex rm_url rm_between ex_emoticon rm_non_words
#' @importFrom stats na.omit
#' @importFrom tokenizers tokenize_words
#' @importFrom stringi stri_extract_all_regex  stri_replace_all stri_extract_all stri_split_boundaries
#' @importFrom utils tail read.csv
#' @return A data frame with one row per message. \code{Mentions} is a list
#'   column containing individual WhatsApp tags in message order, including
#'   repeated tags. Messages without tags have an empty character vector.
#'   Plain @ text and group-wide tags are excluded. With \code{anonymize = TRUE},
#'   tags use the same \code{@Person_X} labels as the anonymized senders. With
#'   \code{anonymize = "add"}, those tags are in \code{Mentions_anon}.
#'   Tags that cannot be matched to a retained sender are omitted from the
#'   anonymized columns.
#'
#' @examples
#' data <- parse_chat(system.file("extdata", "examples", "englishandroid24h.txt", package = "WhatsR"))
#' # The bundled iPhone export uses month/day/year.
#' iphone <- system.file("extdata", "examples", "englishios24h.txt", package = "WhatsR")
#' data <- parse_chat(iphone, date_order = "mdy")
#' @export

parse_chat <- function(path,
                       os = "auto",
                       language = "auto",
                       anonymize = "add",
                       consent = NA,
                       emoji_dictionary = "internal",
                       smilie_dictionary = "wikipedia",
                       rpnl = " start_newline ",
                       verbose = FALSE,
                       date_order = "auto"
                       ) {

  date_order <- match.arg(date_order, c("auto", "dmy", "mdy", "ymd"))

  # Input checking
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path) || !file.exists(path)) {
    stop("'path' must identify an existing WhatsApp transcript, ZIP archive, or export folder.", call. = FALSE)
  }
  if (!(os == "auto" | os == "android" | os == "ios")) {stop("'os' must either be 'android','ios', or 'auto'")}
  if (!is.character(language) || length(language) != 1L || is.na(language) || !nzchar(language)) {
    stop("'language' must be a nonempty string.", call. = FALSE)
  }
  if (!(is.logical(anonymize) | anonymize == "add")) {stop("'anonymize' must be either TRUE, FALSE, or 'add'")}
  if (!(is.character(consent) | is.na(consent))) {stop("'consent' must be either NA or a character vector")}
  if (!(emoji_dictionary == "internal" | file.exists(emoji_dictionary))) {stop("'emoji_dictionary' must be 'internal' or valid path to a dictionary scraped using download_emoji()")}# TODO
  if (!(smilie_dictionary == "emoticons" | smilie_dictionary == "wikipedia")) {stop("'smilie_dictionary' must be 'emoticons' or 'wikipedia'")}
  if (!is.character(rpnl)) {stop("'rpnl' must be a character string")}
  if (!is.logical(verbose)) {stop("'verbose' must be either TRUE or FALSE")}

  if (dir.exists(path)) {
    path <- chat_file_in_folder(path)
    if (verbose) cat(sprintf("Selected export file: %s\n", basename(path)))
  }

  # Read the chat member directly. Parallel parses need no shared extraction
  # directory, and attached documents do not need to be written to disk.
  if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    entries <- utils::unzip(path, list = TRUE)
    transcripts <- entries[grepl("\\.txt$", entries$Name, ignore.case = TRUE), , drop = FALSE]
    if (!nrow(transcripts)) stop("No .txt found inside the .zip export.", call. = FALSE)
    read_member <- function(name, bytes) {
      con <- unz(path, name, open = "rb")
      on.exit(close(con))
      result <- readChar(con, bytes, useBytes = TRUE)
      Encoding(result) <- "UTF-8"
      result
    }
    # Some with-media exports contain an attached .txt document. A supported
    # timestamp in a candidate's opening lines is stronger evidence than size.
    member <- transcripts[1L, ]
    if (nrow(transcripts) > 1L) {
      previews <- vapply(seq_len(nrow(transcripts)), function(i) {
        text <- read_member(transcripts$Name[i], min(transcripts$Length[i], 10000L))
        iconv(text, from = "UTF-8", to = "UTF-8", sub = "")
      }, character(1L))
      starts_ios <- stringi::stri_detect_regex(previews, paste0("\\A[\\h\u200e\u200f\ufeff]*", ios_stamp))
      named_ios <- os != "android" & basename(transcripts$Name) == "_chat.txt" & starts_ios
      score <- stringi::stri_count_regex(previews, ios_header) +
        stringi::stri_count_regex(stringi::stri_replace_all_regex(previews, "[\\p{Cf}]", " "), android_header)
      member <- transcripts[order(!named_ios, -score, -transcripts$Length)[1L], ]
    }
    RawChat <- read_member(member$Name, member$Length)
    if (verbose) cat(sprintf("Detected chat log file: %s\n", basename(member$Name)))
  } else {
    RawChat <- readChar(path, file.info(path)$size, useBytes = TRUE)
  }
  Encoding(RawChat) <- "UTF-8"

  # printing info
  if (verbose) {cat("Imported raw chat file \U2713 \n")}

  ### reducing RawChat to workable size for language and os detection (if necessary) ####
  if (nchar(RawChat) > 10000) {

    excerpt <- substr(RawChat, 1, 10000)
  } else {
    excerpt <- RawChat
  }


  if (os == "auto") {
    # Embedded quoted headers may resemble the other platform. Prefer the
    # export's first header; fall back to counting headers if it has a preamble.
    opening <- stringi::stri_extract_first_regex(excerpt, "^[^\\r\\n]*")
    android_text <- function(text) stringi::stri_replace_all_regex(text, "[\\p{Cf}]", " ")
    if (stringi::stri_detect_regex(opening, ios_header)) {
      os <- "ios"
    } else if (stringi::stri_detect_regex(android_text(opening), android_header)) {
      os <- "android"
    } else {
      counts <- c(android = stringi::stri_count_regex(android_text(excerpt), android_header),
                  ios = stringi::stri_count_regex(excerpt, ios_header))
      if (counts[1L] == counts[2L]) {
        stop("Could not detect the export platform. Specify os = \"android\" or \"ios\".", call. = FALSE)
      }
      os <- names(which.max(counts))
    }
    if (verbose) cat("Automatically detected export platform:", os, "\n")
  }
  profiles <- if (os == "ios") ios_profile_rows(whatsapp_language_table()) else
    android_profile_rows(whatsapp_language_table())
  if (language != "auto" && !nrow(locale_profile_matches(profiles, language))) {
    stop("Unknown export language. Use \"auto\", \"english\", \"german\", or a documented locale for the selected platform.",
         call. = FALSE)
  }

  ParsedChat <- if (os == "ios") {
    parse_ios_localized(RawChat, profiles, language, date_order, rpnl)
  } else {
    parse_android_localized(RawChat, profiles, language, date_order, rpnl)
  }
  language <- attr(ParsedChat, "language")
  ParsedChat$FlatInput <- attr(ParsedChat, "flat_input")

  if (!is.na(consent)) {
    is_system <- ParsedChat$Sender %in% "WhatsApp System Message" | !is.na(ParsedChat$SystemMessage)
    consent_post <- !is_system & !is.na(ParsedChat$Message) & ParsedChat$Message == consent
    consenting_senders <- ParsedChat$Sender[consent_post]
    ParsedChat <- ParsedChat[is_system | ParsedChat$Sender %in% consenting_senders, , drop = FALSE]
    if (nrow(ParsedChat) == 0L) {
      return(finalize_parsed_chat(empty_parsed_chat(ParsedChat$DateTime, anonymize), language, os))
    }
  }

  ### We create handy vectors for used emoji, extracted links, extracted media data
  # and one containing the message without stopwords, emoji, linebreaks, URLs and punctuation

  # extracting links
  if (os == "ios") {
    # iPhone puts some translated media markers directly against the caption.
    # Locations still expose the shared link in the raw URL column.
    link_text <- ifelse(is.na(ParsedChat$Location), ParsedChat$FlatInput, ParsedChat$Message)
    URL <- rm_url(link_text, pattern = ios_url, extract = TRUE)
  } else {
    URL <- rm_url(ParsedChat$Message, pattern = ios_url, extract = TRUE)
  }

  # printing info
  if (verbose) {cat("Extracted Links from text \U2713 \n")}

  #### Extracting emoji

  # importing emoji dictionary
  if (emoji_dictionary == "internal") {

    # using internal emoji dictionary that comes with the package
    EmojiDictionary <- read.csv(system.file("extdata", "parser", "EmojiDictionary.csv", package = "WhatsR"),
                                header = TRUE,
                                stringsAsFactors = FALSE,
                                strip.white = FALSE,
                                colClasses = "character",
                                blank.lines.skip = TRUE
                                )

  } else {

    # using custom emoji dictionary
    EmojiDictionary <- read.csv(emoji_dictionary,
                                header = TRUE,
                                stringsAsFactors = FALSE,
                                strip.white = FALSE,
                                colClasses = "character",
                                blank.lines.skip = TRUE
    )

    # check if custom emoji dictionary is usable and error out if it is not
    if (!("R.native" %in% colnames(EmojiDictionary) &
          "Desc" %in% colnames(EmojiDictionary))) {

      warning("'emoji_dictionary' must either be 'internal' or a valid file path
      to a .csv file created by download_emoji(). Columns 'R.native' and 'Desc'
      must be present in the csv.")
      stop()

    }


  }

  # isolating emoji to get a better and faster matching than methods using stringr, stringi, rm_default or mgsub
  # (sped up using idea from: https://github.com/JBGruber/rwhatsapp/blob/master/R/emoji_lookup.R)
  MessageNumber <- seq_along(ParsedChat$Message)
  emoji_text <- if (os == "ios") ParsedChat$FlatInput else ParsedChat$Message
  CharSplit <- stri_split_boundaries(emoji_text, type = "character")

  # Some app-specific sequences, such as the Olympic Rings, contain several
  # grapheme clusters. Match those sequences before the normal boundaries.
  glyphs <- unique(EmojiDictionary$R.native)
  multi_cluster <- glyphs[which(stringi::stri_count_boundaries(glyphs, type = "character") > 1L)]
  if (length(multi_cluster)) {
    sequences <- multi_cluster[order(nchar(multi_cluster), decreasing = TRUE)]
    patterns <- vapply(sequences, function(glyph) {
      paste0(sprintf("\\x{%X}", utf8ToInt(enc2utf8(glyph))), collapse = "")
    }, character(1L))
    pattern <- paste(patterns, collapse = "|")
    rows <- which(stringi::stri_detect_regex(emoji_text, pattern))
    CharSplit[rows] <- stringi::stri_extract_all_regex(emoji_text[rows], paste0(pattern, "|\\X"))
  }

  # creating split data frame
  SplitFrame <- data.frame(
    MessageNumber = rep(MessageNumber, sapply(CharSplit, length)),
    Emoji = unlist(CharSplit)
  )

  # doing the matching
  R.native <- EmojiDictionary$Desc[match(SplitFrame$Emoji, EmojiDictionary$R.native)]
  SplitFrame <- cbind.data.frame(SplitFrame, R.native)

  # deleting empties
  SplitFrame <- SplitFrame[!is.na(SplitFrame$R.native), ]

  # creating list of vectors for emoji descriptions and glyphs
  EmojiSplitNames <- split(SplitFrame$R.native, SplitFrame$MessageNumber)
  EmojiSplitGlyphs <- split(SplitFrame$Emoji, SplitFrame$MessageNumber)

  # Rows in DF that contain emoji
  EmojiRows <- as.numeric(names(EmojiSplitNames))

  # Adding to dataframe
  Emoji <- rep(NA, dim(ParsedChat)[1])
  EmojiDescriptions <- rep(NA, dim(ParsedChat)[1])
  Emoji[EmojiRows] <- I(EmojiSplitGlyphs)
  EmojiDescriptions[EmojiRows] <- I(EmojiSplitNames)

  # printing info
  if (verbose) {cat("Extracted emoji from text \U2713 \n")}

  ### Creating a 'flattened' message for text mining
 # removing emoji, newlines & media indicators

  Flat <- if (os == "ios") ParsedChat$FlatInput else
    rm_between(ParsedChat$FlatInput, " start_newlin", "e ", replacement = "")

  ### Smilies

  # basic version with prebuild dictionary
  if (smilie_dictionary == "emoticons") {

    Smilies <- ex_emoticon(Flat)

    # printing info
    if (verbose) {cat("Extracted Smilies using prebuild dictionary \U2713 \n")}

  # using a more inclusive custom dictionary
  } else if (smilie_dictionary == "wikipedia") {

    # package version
    smilies <- read.csv(system.file("extdata", "parser", "SmileyDictionary.csv", package = "WhatsR"),
      stringsAsFactors = FALSE
    )$smiley

    # deleting whitespace from smilies column
    smilies <- trimws(smilies)

    # Splitting smilies column
    Smilies <- sapply(strsplit(Flat, " "), function(x) x[x %in% smilies])
    Smilies[lapply(Smilies, length) == 0] <- NA

    # printing info
    if (verbose) {cat("Extracted smilies using custom build dictionary \U2713 \n")}
  }

  # deleting URLs from flattened messages
  Flat <- rm_url(Flat, pattern = ios_url)
  Flat[Flat == "" | Flat == "NULL"] <- NA

  # printing info
  if (verbose) {cat("Deleted URLs from flat text column \U2713 \n")}

  # Deleting all non words
  Flat <- rm_non_words(Flat)

  # printing info
  if (verbose) {cat("Deleted all non-words from flat text column \U2713 \n")}

  # making all empty strings NA
  Flat[nchar(Flat) == 0] <- NA

  # tokenizing the flattened message
  TokVec <- tokenize_words(Flat, lowercase = TRUE)

  # printing info
  if (verbose) {cat("Tokenized flat text column to individual words \U2713 \n")}

  # Reassigment
  DateTime <- ParsedChat$DateTime
  Sender <- ParsedChat$Sender
  Message <- ParsedChat$Message
  Media <- ParsedChat$Media
  Location <- ParsedChat$Location
  SystemMessage <- ParsedChat$SystemMessage

  # Including everything in one data frame
  DF <- data.frame(
    DateTime = DateTime,
    Sender = Sender,
    Message = Message,
    Flat = Flat,
    TokVec = I(TokVec),
    URL = I(URL),
    Media = Media,
    Location = Location,
    Emoji = I(Emoji),
    EmojiDescriptions = I(EmojiDescriptions),
    Smilies = I(Smilies),
    SystemMessage = SystemMessage,
    stringsAsFactors = FALSE
  )


  # Creating new variable for number of Tokens
  # IMPORTANT: [this only counts user-generated tokens, not system messages]
  DF$TokCount <- sapply(DF$TokVec,function(x){

    a <- unlist(x)
    b <- a;
    b[is.na(a)] <- NA
    b[!is.na(a)] <- length(x)
    return(as.numeric(b[1]))

  })


  # fixing issue with character NAs
  DF$Flat[DF$Flat == "NA"] <- NA

  # printing info
  if (verbose) {cat("Created Dataframe containing all columns \U2713 \n")}

  if (anonymize != FALSE) {
    domain_urls <- I(lapply(DF$URL, anonymize_url_domains))
  }

  # anonymizing chat participant names and mentions and removing system messages
  if (anonymize == TRUE) {
    DF$URL <- domain_urls

    # only anonymize when there is still consenting people in the chat, if it's only System messages, Sender don't need to be anonymized
    # We still need to add/remove the respective empty columns though
    if (length(unique(DF$Sender)) == 1 & unique(DF$Sender)[1] == "WhatsApp System Message") {

      # removing columns
      DF <- DF[,!(names(DF) %in% c("Message","Flat","TokVec","SystemMessage"))]


    } else {

      Anons <- paste(rep("Person", length(unique(DF$Sender[DF$Sender != "WhatsApp System Message"]))),
                     seq(1, length(unique(DF$Sender[DF$Sender != "WhatsApp System Message"])), 1),
                     sep = "_"
      )

      # create Anon Lookup table
      AnonLookupTable <- cbind.data.frame(Sender = unique(DF$Sender[DF$Sender != "WhatsApp System Message"]), Anon = Anons, stringsAsFactors = FALSE)

      # factorizing Sender column and anonymizing it
      DF$Sender <- factor(DF$Sender, levels = unique(DF$Sender))
      levels(DF$Sender)[levels(DF$Sender) != "WhatsApp System Message"] <- AnonLookupTable$Anon

      # print info
      if (verbose) {cat("Anonymized names of chat participants and deleted personable identifiable information \U2713 \n")}

      # Removing message content for anonymization
      DF <- DF[,!(names(DF) %in% c("Message","Flat","TokVec","SystemMessage"))]

      # print info
      if (verbose) {cat("Deleted all columns containing message content for anonymization. \U2713 \n")}

      # Reduce media column to file types
      DF$Media <- private_media_type(DF$Media)

      # print info
      if (verbose) {cat("Reduced filenames (if contained) to file extensions for anonymization \U2713 \n")}

      # anonymizing live locations
      DF$Location[!is.na(DF$Location) & grepl("https?://", DF$Location, ignore.case = TRUE)] <- "Location shared"

      # print info
      if (verbose) {cat("Replaced shared locations with placeholders \U2713 \n")}

      # printing info
      if (verbose) {cat("Finished anonymization \U2713 \n")}

    }


    }

  if (anonymize == "add") {

    # only anonymize when there is still consenting people in the chat, if it's only System messages, Sender don't need to be anonymized
    if (length(unique(DF$Sender)) == 1 & unique(DF$Sender)[1] == "WhatsApp System Message") {

      # adding empty columns
      DF <- cbind.data.frame(DF[,1:2],
                             Sender_anon = rep(NA,dim(DF)[1]),
                             DF[,3:6],
                             URL_anon = domain_urls,
                             Media = I(DF[,7]),
                             Media_anon = I(rep(NA,dim(DF)[1])),
                             Location = DF[,8],
                             Location_anon = rep(NA,dim(DF)[1]),
                             DF[,9:13])

    } else {


    Anons <- paste(rep("Person", length(unique(DF$Sender[DF$Sender != "WhatsApp System Message"]))),
                   seq(1, length(unique(DF$Sender[DF$Sender != "WhatsApp System Message"])), 1),
                   sep = "_"
    )

    # create Anon Lookup table
    AnonLookupTable <- cbind.data.frame(Sender = unique(DF$Sender[DF$Sender != "WhatsApp System Message"]), Anon = Anons, stringsAsFactors = FALSE)

    # factorizing Sender column and anonymizing it
    DF$Sender_anon <- factor(DF$Sender, levels = unique(DF$Sender))
    levels(DF$Sender_anon)[levels(DF$Sender_anon) != "WhatsApp System Message"] <- AnonLookupTable$Anon

    # print info
    if (verbose) {cat("Anonymized names of chat participants and deleted personable identifiable information \U2713 \n")}

    # Reduce media column to file types
    DF$Media_anon <- private_media_type(DF$Media)

    # print info
    if (verbose) {cat("Reduced filenames (if contained) to file extensions for anonymization \U2713 \n")}

    # Anonymizing live locations
    DF$Location_anon <- DF$Location
    DF$Location_anon[!is.na(DF$Location) & grepl("https?://", DF$Location, ignore.case = TRUE)] <- "Location shared"

    # print info
    if (verbose) {cat("Replaced shared locations with placeholders \U2713 \n")}

    # printing info
    if (verbose) {cat("Finished anonymization \U2713 \n")}

    # pasting together combined dataframe
    DF <- cbind.data.frame(DF[,1:2],
                           Sender_anon = DF$Sender_anon,
                           DF[,3:6],
                           URL_anon = domain_urls,
                           Media = I(DF[,7]),
                           Media_anon = I(DF$Media_anon),
                           Location = DF[,8],
                           Location_anon = DF$Location_anon,
                           DF[,9:13])


    # printing info
    if (verbose) {cat("Added anonymized variables to non-anonymous data frame \U2713 \n")}

    }


  }

  mentions <- extract_chat_mentions(Message, Sender)
  if (anonymize == TRUE) {
    DF$Mentions <- I(anonymize_chat_mentions(mentions, Sender, as.character(DF$Sender)))
  } else {
    DF$Mentions <- I(mentions)
    if (anonymize == "add") {
      DF$Mentions_anon <- I(anonymize_chat_mentions(mentions, Sender, as.character(DF$Sender_anon)))
    }
  }

  finalize_parsed_chat(DF, language, os)
}

chat_file_in_folder <- function(path) {
  files <- list.files(path, pattern = "\\.(txt|zip)$", full.names = TRUE, ignore.case = TRUE)
  files <- files[utils::file_test("-f", files)]
  is_text <- grepl("\\.txt$", files, ignore.case = TRUE)
  # A media export can include ordinary .txt attachments. Inspect only a
  # bounded prefix of each candidate, using the same headers as parse_chat().
  looks_like_chat <- function(file) {
    bytes <- readBin(file, "raw", n = 10000L)
    if (!length(bytes) || any(bytes == as.raw(0))) return(FALSE)
    preview <- iconv(rawToChar(bytes), from = "UTF-8", to = "UTF-8", sub = "")
    stringi::stri_detect_regex(preview, ios_header) ||
      stringi::stri_detect_regex(stringi::stri_replace_all_regex(preview, "[\\p{Cf}]", " "), android_header)
  }
  transcripts <- Filter(looks_like_chat, files[is_text])
  candidates <- if (length(transcripts)) transcripts else files[!is_text]
  if (!length(candidates)) {
    stop("No WhatsApp transcript (.txt) or ZIP archive found at the top level of the folder.", call. = FALSE)
  }
  if (length(candidates) > 1L) {
    stop("Multiple possible exports in this folder. Pass the path to one .txt or .zip file.", call. = FALSE)
  }
  candidates[[1L]]
}

finalize_parsed_chat <- function(data, language, os) {
  data$TimeOrder <- order(data$DateTime)
  data$DisplayOrder <- seq_len(nrow(data))
  attr(data, "parsedAt") <- as.POSIXct(Sys.time())
  attr(data, "language") <- language
  attr(data, "detectedOS") <- os
  data
}

empty_parsed_chat <- function(timestamps, anonymize) {
  empty_list <- I(list())
  data <- data.frame(
    DateTime = timestamps, Sender = character(), Message = character(),
    Flat = character(), TokVec = empty_list,
    URL = I(structure(list(), class = c("extracted", "list"))),
    Media = character(), Location = character(), Emoji = empty_list,
    EmojiDescriptions = empty_list, Smilies = empty_list,
    SystemMessage = character(), TokCount = numeric()
  )
  if (anonymize == TRUE) {
    data$Sender <- factor()
    data$URL <- empty_list
    data <- data[!names(data) %in% c("Message", "Flat", "TokVec", "SystemMessage")]
  } else if (anonymize == "add") {
    data <- cbind.data.frame(
      data[c("DateTime", "Sender")], Sender_anon = factor(),
      data[c("Message", "Flat", "TokVec", "URL")], URL_anon = empty_list,
      Media = I(character()), Media_anon = I(character()),
      data["Location"], Location_anon = character(),
      data[c("Emoji", "EmojiDescriptions", "Smilies", "SystemMessage", "TokCount")]
    )
  }
  data$Mentions <- empty_list
  if (anonymize == "add") data$Mentions_anon <- empty_list
  data
}

anonymize_url_domains <- function(urls) {
  authority <- sub("^(?:[A-Za-z][A-Za-z0-9+.-]*:)?//", "", urls, perl = TRUE)
  authority <- sub("[/\\\\?#].*", "", authority, perl = TRUE)
  host <- sub("^.*@", "", authority)
  host <- sub(":[0-9]+$", "", host)
  host <- sub("\\.$", "", host)

  # Keep only dotted domain names. Reject IP literals and unparseable authorities.
  label <- "[\\p{L}\\p{N}](?:[\\p{L}\\p{M}\\p{N}-]*[\\p{L}\\p{M}\\p{N}])?"
  domain <- paste0("\\A(?:", label, "\\.)+", label, "\\z")
  valid <- stringi::stri_detect_regex(host, domain) & !grepl("\\.[0-9]+$", host)
  host[is.na(valid) | !valid] <- NA_character_
  stringi::stri_trans_tolower(host, locale = "en")
}

parse_chat_timestamps <- function(timestamps, date_order) {
  date_order <- match.arg(date_order, c("auto", "dmy", "mdy", "ymd"))

  parse_order <- function(order) {
    parse_date_time(timestamps, orders = paste(order, c("HMS", "HM", "IMp", "IMSp")),
                    tz = "UTC", quiet = TRUE)
  }

  if (date_order != "auto") {
    result <- parse_order(date_order)
    if (anyNA(result)) {
      example <- timestamps[which(is.na(result))[1L]]
      stop(sprintf('Timestamp "%s" is invalid for date_order = "%s".', example, date_order),
           call. = FALSE)
    }
    return(result)
  }

  dmy <- parse_order("dmy")
  mdy <- parse_order("mdy")
  if (!anyNA(dmy)) {
    if (!anyNA(mdy) && any(dmy != mdy)) {
      warning('Ambiguous dates in this export. Assuming day/month/year. Set date_order = "mdy" for US dates or "dmy" to confirm day/month/year.',
              call. = FALSE)
    }
    return(dmy)
  }
  if (!anyNA(mdy)) return(mdy)

  example_dmy <- timestamps[which(is.na(dmy))[1L]]
  example_mdy <- timestamps[which(is.na(mdy))[1L]]
  stop(sprintf('No single date order works for this export. Day/month/year cannot parse "%s" and month/day/year cannot parse "%s".',
               example_dmy, example_mdy), call. = FALSE)
}
