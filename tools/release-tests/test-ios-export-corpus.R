# Run the complete device corpus by pointing WHATSR_IOS_CORPUS at its 1on1
# directory (the directory containing export-index.tsv).
test_that("the indexed iPhone ZIPs reproduce the same conversation across settings", {
  root <- Sys.getenv("WHATSR_IOS_CORPUS")
  if (!dir.exists(root)) stop("Set WHATSR_IOS_CORPUS to the iPhone export folder.")
  index <- read.delim(file.path(root, "export-index.tsv"), stringsAsFactors = FALSE)
  archive <- file.path(root, index$archive)
  expect_true(all(file.exists(archive)))
  extracted <- tempfile()
  dir.create(extracted)
  on.exit(unlink(extracted, recursive = TRUE))

  read_records <- function(path) {
    con <- unz(path, "_chat.txt", open = "rb")
    on.exit(close(con))
    len <- utils::unzip(path, list = TRUE)
    raw <- readBin(con, "raw", n = len$Length[len$Name == "_chat.txt"])
    text <- rawToChar(raw)
    Encoding(text) <- "UTF-8"
    strsplit(text, "\r\n", fixed = TRUE)[[1L]]
  }
  ref <- read_records(archive[index$case == "WAX-514"])
  stamp <- function(records) sub("^[^[]*\\[([^]]+)\\][\\s\\S]*$", "\\1", records, perl = TRUE)
  time <- as.POSIXct(stamp(ref), "%m/%d/%y, %H:%M:%S", tz = "UTC")
  expect_length(time, 173L)
  expect_false(anyNA(time))
  # Human-identified system events and location shares in the English export.
  notices <- c(1,36,37,42,43,48,55,90,91,94,97,98,101,108,109,115,117,119,120,
               121,142,144,146,148,152,163,164,165,167,168,169,171,172)
  media <- grep("attached:|omitted$", ref)
  profiles <- ios_profile_rows(whatsapp_language_table())
  for (i in seq_len(nrow(index))) {
    raw <- read_records(archive[i])
    headers <- stamp(raw)
    # Dec 6 and 7 are known from the original chat. Some devices ignored the
    # selected date/clock settings, so derive the override from the first record.
    first_date <- stringi::stri_extract_first_regex(ascii_export_digits(headers[1L]), ios_date)
    fields <- as.integer(strsplit(first_date, "[./-]")[[1L]])
    order <- if (fields[1L] == 2026L) "ymd" else if (fields[1L] == 12L) "mdy" else "dmy"
    d <- parse_chat(archive[i], tz = "UTC", anonymize = "add", date_order = order)
    label <- index$archive[i]
    transcript <- utils::unzip(archive[i], files = "_chat.txt", exdir = extracted)
    from_text <- parse_chat(transcript, tz = "UTC", anonymize = "add", date_order = order)
    attr(from_text, "parsedAt") <- attr(d, "parsedAt")
    expect_identical(from_text, d, info = label)
    expect_identical(attr(d, "detectedOS"), "ios", info = label)
    expect_equal(nrow(d), length(raw), info = label)
    warnings <- character()
    auto <- withCallingHandlers(parse_chat(archive[i], tz = "UTC", anonymize = FALSE), warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    expect_length(warnings, if (order == "ymd") 0L else 1L)
    if (length(warnings)) expect_match(warnings, "Ambiguous dates")
    if (order == "mdy") {
      # 12/6/26 and 12/7/26 are genuinely ambiguous in the chat's headers.
      expect_setequal(as.character(as.Date(auto$DateTime)), c("2026-06-12", "2026-07-12"))
    } else {
      expect_identical(auto$DateTime, d$DateTime, info = label)
    }
    # The first collection contained one more disappearing user message.
    keep <- which(!grepl("Hans disappearing-message Fixture", raw, fixed = TRUE))
    expect_equal(length(keep), 173L, info = label)
    drift <- abs(as.numeric(d$DateTime[keep]) - as.numeric(time))
    expect_true(all(drift <= 6), info = label)
    expect_equal(which(!is.na(d$SystemMessage[keep])), notices, info = label)
    expect_equal(which(!is.na(d$Media[keep])), media, info = label)
    expect_equal(which(!is.na(d$Location[keep])), c(159L, 160L), info = label)
    expect_true(grepl("] Sample: header-shaped text", d$Message[keep[70L]], fixed = TRUE), info = label)
    expect_true(grepl("] Sample continuation", d$Message[keep[114L]], fixed = TRUE), info = label)
    expect_identical(d$URL[[keep[102L]]], "https://example.com/photo", info = label)
    expect_identical(d$URL[[keep[18L]]], c("HTTPS://example.org", "https://example.net"), info = label)
    files <- setdiff(utils::unzip(archive[i], list = TRUE)$Name, "_chat.txt")
    expect_true(all(files %in% d$Media), info = label)
    expect_false(any(grepl("[/\\\\]|[0-9]{8}-", d$Media_anon)), info = label)
    # Exercise the generator's formatter against every actual exported header.
    digits <- ascii_export_digits(headers[1L])
    half <- !grepl("18[:.]35", digits)
    clock <- if (half) "ampm" else "24h"
    format <- index$date_format[i]
    if (format %in% c("DF01", "DF02")) format <- if (order == "mdy") "DF01" else "DF02"
    profile <- ios_fixture_profile(index$system_language[i], clock, !length(files), format)
    built <- format_ios_fixture_times(d$DateTime, profile, clock)
    expect_identical(built, paste0("[", headers, "] "), info = label)

    # Check the public generator against the original notices for this export.
    # Only the test participant and event title change in the generated chat.
    simulated <- create_chatlog(os = "ios", language = index$system_language[i],
                                time_format = clock, date_format = format,
                                media_excluded = !length(files), path = NA)
    sender_prefix <- "^[^]]*\\] [^\\r\\n]+?:(?: |(?=[\u200e\u200f]|$))"
    bodies <- sub(sender_prefix, "", simulated, perl = TRUE)
    original <- sub(sender_prefix, "", raw[keep[notices]], perl = TRUE)
    for (notice in unique(original)) {
      pieces <- stringi::stri_split_regex(notice, "Hans Timeline|Hans Synthetic event|Fixture event - edit and cancel")[[1L]]
      pattern <- paste0("\\A", paste0("\\Q", pieces, "\\E", collapse = ".+?"), "\\z")
      expect_true(any(stringi::stri_detect_regex(bodies, pattern)), info = label)
    }
  }
})
