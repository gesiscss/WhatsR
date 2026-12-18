test_that("all indexed group ZIPs match the native group history", {
  root <- Sys.getenv("WHATSR_GROUP_CORPUS")
  if (!dir.exists(root)) stop("Set WHATSR_GROUP_CORPUS to the group export folder.")
  index <- read.delim(file.path(root, "group-language-exports.tsv"), check.names = FALSE)
  expect_identical(as.integer(table(tolower(index$platform))), c(328L, 154L))
  archives <- file.path(root, index$archive)
  expect_true(all(file.exists(archives)))
  # Independently annotated rows in the English Android and German iPhone
  # exports. The Android reference includes a fake header within message 29.
  android_notices <- c(1:8, 10, 19:21, 28, 31, 35, 41:44, 47:48, 51:54, 101,
                       137:139, 141, 145, 156:157, 160, 164:166, 169:176,
                       190, 192:193, 196:205)
  android_notices <- android_notices - (android_notices > 30L)
  ios_notices <- c(1:10, 19:25, 28, 30:34, 37, 42:46, 93, 95:96, 129:131,
                   133, 137, 141, 144:148, 151, 154:157, 160:165,
                   177:179, 181:182, 185:196)
  # Read the reference clocks independently of the parser. The iPhone
  # retained slightly different seconds in some archives of this chat.
  native_clock <- function(case, ios) {
    row <- index[index$case == case, ]
    path <- file.path(root, dirname(row$archive), row$transcript)
    text <- readChar(path, file.info(path)$size, useBytes = TRUE)
    Encoding(text) <- "UTF-8"
    lines <- strsplit(text, if (ios) "\r\n" else "\n", fixed = TRUE)[[1L]]
    lines <- normalize_export_text(lines)
    if (ios) {
      stamp <- stringi::stri_match_first_regex(lines, "^\\[([^]]+)\\]")[, 2L]
      as.POSIXct(stamp, format = "%m/%d/%y, %I:%M:%S %p", tz = "UTC")
    } else {
      stamp <- stringi::stri_extract_first_regex(lines, "^\\d{1,2}/\\d{1,2}/\\d{2}, \\d{1,2}:\\d{2} [AP]M")
      as.POSIXct(stamp[!is.na(stamp)], format = "%m/%d/%y, %I:%M %p", tz = "UTC")
    }
  }
  android_time <- native_clock("WHGR-AND-045", FALSE)
  ios_time <- native_clock("WHGR-IOS-109", TRUE)
  for (i in seq_len(nrow(index))) {
    x <- index[i, ]
    transcript <- file.path(root, dirname(x$archive), x$transcript)
    text <- readChar(transcript, file.info(transcript)$size, useBytes = TRUE)
    Encoding(text) <- "UTF-8"
    ios <- tolower(x$platform) == "iphone"
    date_pattern <- if (ios) ios_date else android_date
    header <- stringi::stri_extract_first_regex(text, "[^\\r\\n]+")
    date <- stringi::stri_extract_first_regex(ascii_export_digits(strip_export_direction_marks(header)), date_pattern)
    fields <- as.integer(strsplit(date, "[/.-]")[[1L]])
    # The controlled chat occurred on December 10, 2026. All its dates
    # were recorded on this date, including the exports with short years.
    order <- if (fields[1L] %in% c(26L, 2026L)) "ymd" else if (fields[1L] == 12L) "mdy" else "dmy"
    d <- parse_chat(archives[i], tz = "UTC", date_order = order, anonymize = FALSE, rpnl = "\n")
    expected <- if (ios) ios_notices else android_notices
    n <- if (ios) 197L else 205L
    # The disappearing user message was still present in early iPhone exports.
    if (ios && grepl("The Group walk Starts at noon.", text, fixed = TRUE)) {
      expected <- expected + (expected >= 10L)
      n <- n + 1L
    }
    expect_identical(attr(d, "detectedOS"), if (ios) "ios" else "android", info = x$case)
    expect_equal(nrow(d), n, info = x$case)
    expect_identical(which(!is.na(d$SystemMessage)), as.integer(expected), info = x$case)
    expect_true(all(d$Sender[expected] == "WhatsApp System Message"), info = x$case)
    reference <- if (ios) ios_time else android_time
    actual <- if (ios && n == 198L) d$DateTime[-10L] else d$DateTime
    expect_equal(length(actual), length(reference), info = x$case)
    expect_true(all(abs(as.numeric(actual) - as.numeric(reference)) <= if (ios) 1 else 0), info = x$case)
    expect_equal(sum(!is.na(d$Media)), if (ios) 56L else 50L, info = x$case)
    members <- utils::unzip(archives[i], list = TRUE)$Name
    attached <- basename(members[!endsWith(members, "/")])
    attached <- setdiff(attached, x$transcript)
    expect_true(all(attached %in% d$Media), info = x$case)
    expect_equal(sum(!is.na(d$Location)), 6L, info = x$case)
    expect_equal(sum(lengths(d$Mentions)), 6L, info = x$case)
    if (!ios) expect_match(d$Message[29L], "\n\n13.12.26, 14:05 - Friday walk:", fixed = TRUE, info = x$case)
  }
})
