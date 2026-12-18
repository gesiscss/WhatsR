test_that("the bundled transcripts and parsed sample reflect the current format", {
  bundled <- function(file) {
    system.file("extdata", "examples", file, package = "WhatsR", mustWork = TRUE)
  }
  android <- parse_chat(bundled("englishandroid24h.txt"), anonymize = "add")
  iphone <- parse_chat(bundled("englishios24h.txt"), anonymize = "add", date_order = "mdy")

  expect_identical(attr(android, "detectedOS"), "android")
  expect_identical(attr(iphone, "detectedOS"), "ios")
  expect_identical(attr(android, "language"), NA_character_)
  expect_identical(attr(iphone, "language"), "en")
  for (chat in list(android, iphone)) {
    expect_equal(nrow(chat), 150L)
    expect_true(all(c("Sender_anon", "Media_anon", "Mentions", "Mentions_anon") %in% names(chat)))
    expect_true(any(!is.na(chat$SystemMessage)))
    expect_true(any(!is.na(chat$Media)))
    expect_true(any(!is.na(chat$Location)))
  }

  expect_equal(length(unique(android$Sender[is.na(android$SystemMessage)])), 3L)
  expect_equal(length(unique(iphone$Sender[is.na(iphone$SystemMessage)])), 2L)
  expect_equal(sum(lengths(android$Mentions)), 6L)
  expect_equal(sum(lengths(android$Mentions_anon)), 6L)
  expect_true(all(c("notebook", "library") %in% unlist(android$TokVec)))

  attr(android, "parsedAt") <- NULL
  expect_identical(readRDS(bundled("ParsedWhatsAppChat.rds")), android)
})
