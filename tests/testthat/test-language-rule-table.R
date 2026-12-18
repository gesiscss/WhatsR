test_that("export language reflects the specificity of matching locales", {
  expect_identical(export_language("auto", "de-DE"), "de-DE")
  expect_identical(export_language("auto", c("en-GB", "en-US")), "en")
  expect_identical(export_language("auto", c("es-419", "es-ES")), "es")
  expect_identical(export_language("auto", c("fr-CA", "fr-FR")), "fr")
  expect_identical(export_language("auto", c("en-US", "mt-MT")), NA_character_)
  expect_identical(export_language("auto", character()), NA_character_)
  expect_identical(export_language("en-US", c("en-US", "en-GB")), "en-US")
})

test_that("locale, timestamp and export rule tables have independent schemas", {
  read_table <- function(file) {
    path <- system.file("extdata", "parser", file, package = "WhatsR",
                        mustWork = TRUE)
    tab <- read.csv(path, fileEncoding = "UTF-8", colClasses = "character",
                    na.strings = character())
    expect_equal(length(readLines(path, encoding = "UTF-8")), nrow(tab) + 1L)
    tab
  }
  rules <- read_table("Languages.csv")
  locales <- read_table("Locales.csv")
  timestamps <- read_table("TimestampFormats.csv")
  expect_named(rules, c("Language", "OS", "Field", "Key", "Qualifier", "Value", "Pattern"))
  expect_named(locales, c("Language", "OS", "LanguageName", "DateOrder", "Zero"))
  expect_named(timestamps, c("Language", "OS", "TimestampFormat", "DateFormat",
                             "ChatType",
                             "Format", "AM", "PM", "Signature", "Hour", "Period"))
  for (tab in list(rules, locales, timestamps)) {
    clock <- tab$TimestampFormat
    expect_identical(do.call(order, c(list(tab$Language, tab$OS),
                                    if (!is.null(clock)) list(clock),
                                    list(method = "radix"))), seq_len(nrow(tab)))
  }
  expect_false(any(grepl("[\r\n\t]", c(rules$Value, rules$Pattern))))
  date <- nzchar(timestamps$DateFormat)
  expect_true(all(timestamps$OS[date] == "ios" &
                  timestamps$DateFormat[date] %in% names(ios_date_formats) &
                  grepl("{date}", timestamps$Format[date], fixed = TRUE)))
  patterns <- unique(rules$Pattern[nzchar(rules$Pattern)])
  expect_false(anyNA(stringi::stri_detect_regex("", patterns)))
  expect_true(all(nzchar(rules$Value) | nzchar(rules$Pattern)))
  notices <- rules$Field %in% c("ObservedSystem", "ObservedGroupSystem")
  expect_true(all(nzchar(rules$Key[notices]) & nzchar(rules$Pattern[notices])))
  expect_true(all(rules$Qualifier[notices] %in% c("whole", "attributed", "either", "sender")))

  profiles <- whatsapp_language_table()
  expect_identical(assemble_language_profiles(rules[nrow(rules):1L, ], locales, timestamps),
                   profiles)
  expect_equal(nrow(android_profile_rows(profiles)), 82L)
  expect_equal(nrow(ios_profile_rows(profiles)), 60L)
})

test_that("group notice regexes recognize values outside the collected examples", {
  profiles <- whatsapp_language_table()
  cases <- data.frame(
    profile = c("en-USios", "en-USios", "fr-FRios", "ja-JPios", "ar-SAios",
                "de-DEandroid", "de-DEandroid", "en-USandroid", "ja-JPios", "ar-SAios"),
    style = c(rep("attributed", 5L), rep("whole", 3L), "attributed", "attributed"),
    key = c("missed_voice", "video", "missed_video", "voice", "missed_voice",
            "name_other", "event_update", "multiple_added", "timer_other_on", "timer_other_on"),
    text = c(
      "Missed voice call, 127 sec • 39 joined",
      "Video call, 1 hr, 23 min and 45 sec • 40 joined",
      "Appel vidéo manqué, 2 h 51 min • 24 ont rejoint l’appel",
      "音声通話, 1時間25分 • 17人が参加",
      "مكالمة صوتية فائتة, ١٥ دقيقة • انضم ٣٧",
      "Zoë (Support) 🔧 hat den Gruppennamen von „Projekt: Köln 2029“ zu „Café [Nord]“ geändert.",
      "🗓 Aktualisierung von Sprint: 13. Sitzung",
      "Zoë [Ops], Ren Ishii and Mia K. were added.",
      "高橋さんが消えるメッセージをオンにしました。 保持した場合を除き、新規メッセージは送信後7日でこのチャットから消えます。 タイマーを変更",
      "فعّل مريم الرسائل ذاتية الاختفاء. ستختفي الرسائل الجديدة من هذه الدردشة بعد ٧ أيام من إرسالها، ما لم يتم الاحتفاظ بها. تغيير المؤقِّت"
    )
  )
  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]
    rows <- profiles[profiles$Settings == case$profile, ]
    rules <- group_notice_patterns(rows, case$style)
    patterns <- rules[rules[, 1L] == case$key, 2L]
    expect_true(matches_notice_patterns(normalize_export_text(case$text), patterns),
                info = paste(case$profile, case$key))
  }

  android <- group_notice_patterns(profiles[profiles$Settings == "de-DEandroid", ], "whole")
  expect_false(matches_notice_patterns("Mara: Felix hat die Gruppe verlassen.", android[, 2L]))
  ios <- group_notice_patterns(profiles[profiles$Settings == "en-USios", ], "attributed")
  expect_false(matches_notice_patterns("Missed voice call, reminder • 39 joined", ios[, 2L]))
})
