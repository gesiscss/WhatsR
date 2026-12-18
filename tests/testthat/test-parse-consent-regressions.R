test_that("consent filtering returns a typed empty chat when no rows qualify", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeLines(c("[01-29-2018, 23:33:00] Alice: Hello",
               "[01-29-2018, 23:45:01] Bob: Hello"), path)

  for (mode in list(FALSE, TRUE, "add")) {
    parse <- function(...) parse_chat(path, os = "ios", language = "english",
                                      anonymize = mode, ...)
    original <- parse()
    expect_no_warning(result <- parse(consent = "I consent"))
    expect_s3_class(result, "data.frame")
    expect_equal(nrow(result), 0L)
    expect_identical(names(result), names(original))
    expect_identical(lapply(result, class), lapply(original, class))
    expect_identical(attr(result$DateTime, "tzone"), "Europe/Berlin")
    expect_identical(attr(result, "tz"), "Europe/Berlin")
    expect_identical(result$TimeOrder, integer())
    expect_identical(result$DisplayOrder, integer())
    expect_identical(attr(result, "detectedOS"), "ios")
    expect_identical(attr(result, "language"), "english")
    expect_s3_class(attr(result, "parsedAt"), "POSIXct")
  }
})

test_that("system notices remain when no participant consents", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  notice <- "Messages and calls are end-to-end encrypted. No one outside of this chat, not even WhatsApp, can read or listen to them."
  writeLines(c(paste("[01-29-2018, 23:33:00]", notice),
               "[01-29-2018, 23:45:01] Bob: Hello"), path)

  result <- parse_chat(path, os = "ios", language = "english", consent = "I consent",
                       anonymize = FALSE)
  expect_identical(as.character(result$Sender), "WhatsApp System Message")
  expect_identical(result$SystemMessage, notice)
})
