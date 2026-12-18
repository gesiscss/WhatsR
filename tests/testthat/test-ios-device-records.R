test_that("real iPhone records parse and format across all captured settings", {
  dest <- tempfile()
  on.exit(unlink(dest, recursive = TRUE))
  utils::unzip(test_path("fixtures", "chats", "ios-device-records.zip"), exdir = dest)
  index <- read.delim(file.path(dest, "index.tsv"))
  expect_equal(length(unique(index$locale)), 60L)
  expect_setequal(unique(index$date_format), names(ios_date_formats))
  profiles <- ios_profile_rows(whatsapp_language_table())
  expect_setequal(index$locale, profiles$Locale)
  for (i in seq_len(nrow(index))) {
    row <- index[i, ]
    fmt <- row$date_format
    order <- if (fmt %in% c("DF01", "DF03")) "mdy" else if (fmt %in% c("DF07", "DF08", "DF09")) "ymd" else "dmy"
    path <- file.path(dest, row$file)
    parsed <- parse_chat(path, anonymize = "add", date_order = order, tz = "UTC")
    label <- paste(row$case, row$locale, row$date_format)
    expect_identical(attr(parsed, "detectedOS"), "ios", info = label)
    expect_equal(nrow(parsed), 9L, info = label)
    expect_identical(which(!is.na(parsed$SystemMessage)), c(1L, 5L, 7L, 8L), info = label)
    expect_identical(which(!is.na(parsed$Media)), c(2L, 4L), info = label)
    expect_identical(as.character(parsed$Media_anon[c(2L, 4L)]),
                     if (row$media == "WITH MEDIA") c("webp", "jpg") else rep("Media omitted", 2L), info = label)
    expect_identical(format(parsed$DateTime[c(1L, 9L)], "%Y-%m-%d %H", tz = "UTC"),
                     c("2026-12-06 18", "2026-12-07 02"), info = label)
    expect_match(parsed$Message[6L], "Sample: header-shaped text", fixed = TRUE)
    expect_identical(parsed$Flat[4L], "Hans Photo", info = label)
    expect_identical(parsed$URL[[4L]], "HTTPS://example.org", info = label)
    expect_identical(parsed$URL_anon[[4L]], "example.org", info = label)
    profile <- ios_fixture_profile(row$locale, row$time_format, row$media == "WITHOUT MEDIA", fmt)
    raw <- readChar(path, file.info(path)$size, useBytes = TRUE)
    Encoding(raw) <- "UTF-8"
    records <- strsplit(raw, "\r\n", fixed = TRUE)[[1L]]
    headers <- sub("^[^[]*(\\[[^]]+\\] )[\\s\\S]*$", "\\1", records, perl = TRUE)
    expect_identical(format_ios_fixture_times(parsed$DateTime, profile, row$time_format), headers, info = label)
  }
})

test_that("create_chatlog emits complete localized iPhone notices and real media syntax", {
  dest <- tempfile()
  dir.create(dest)
  on.exit(unlink(dest, recursive = TRUE))
  samples <- file.path(dest, "samples")
  utils::unzip(test_path("fixtures", "chats", "ios-device-records.zip"), exdir = samples)
  index <- read.delim(file.path(samples, "index.tsv"))
  for (locale in c("zh-Hans", "ar-SA", "vi-VN", "bn-BD")) {
    for (excluded in c(FALSE, TRUE)) {
      real <- index[index$locale == locale & (index$media == "WITHOUT MEDIA") == excluded, ][1L, ]
      sample <- readLines(file.path(samples, real$file), encoding = "UTF-8")
      # Keep the exported delimiter, directional mark and surrounding punctuation.
      marker <- sub("^[^]]*\\] [^:]+:", "", sample[2L])
      start <- sub("^[^]]*\\] [^:]+:", "", sample[1L])
      args <- list(os = "ios", language = locale, time_format = real$time_format, n_media = 10L,
                   media_excluded = excluded, path = dest, chatname = paste(locale, excluded, sep = "-"))
      set.seed(102)
      built <- do.call(create_chatlog, args)
      expect_length(built, 250L)
      expect_true(endsWith(built[1L], start))
      marked <- grepl("^[\u200e\u200f]\\[", built)
      expect_equal(sum(marked), 10L)
      profile <- ios_fixture_profile(locale, real$time_format, excluded, NULL)
      body <- sub("^[^]]*\\] [^:]+: ?", "", built)
      patterns <- profile_pairs(profile$ObservedSystemPattern)[, 2L]
      normalized <- normalize_export_text(body)
      for (pattern in patterns) {
        expect_true(any(matches_notice_patterns(normalized, pattern)), info = locale)
      }
      if (!excluded) {
        marker <- sub("[0-9]{8}-STICKER-[^<>]*?\\.webp", "{file}", marker)
        wrapped <- sub("[0-9]{8}-(PHOTO|VIDEO|AUDIO|STICKER)-[0-9-]+\\.[[:alnum:]]+", "{file}", built[marked])
        expect_true(all(endsWith(wrapped, marker)), info = locale)
      } else {
        expect_true(all(body[marked] %in% profile$media), info = locale)
      }
      path <- file.path(dest, paste0(args$chatname, ".txt"))
      raw <- readChar(path, file.info(path)$size, useBytes = TRUE)
      expect_identical(stringi::stri_count_fixed(raw, "\r\n"), 250L)
    }
  }
  for (locale in c("Urdu", "Bengali")) {
    expect_error(create_chatlog(os = "ios", language = locale, time_format = "24h", path = NA), "No real 24h")
  }
  expect_error(create_chatlog(os = "android", date_format = "DF09", path = NA), "iPhone")
  expect_error(create_chatlog(os = "ios", date_format = "DF10", path = NA), "date_format")
})

test_that("a quoted Android header cannot switch a single iPhone record to Android", {
  # One record from WAX-514, including its original embedded line breaks.
  text <- "[12/6/26, 19:24:09] Hans Timeline: Multiline fixture\n\n06.12.26, 18:00 - Fixture: continuation"
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeChar(text, path, eos = NULL, useBytes = TRUE)
  parsed <- parse_chat(path, anonymize = FALSE, rpnl = " | ", date_order = "mdy")
  expect_identical(attr(parsed, "detectedOS"), "ios")
  expect_equal(nrow(parsed), 1L)
  expect_match(parsed$Message, " |  | 06.12.26, 18:00 - Fixture: continuation", fixed = TRUE)
  expect_match(parsed$Flat, "continuation", fixed = TRUE)
})
