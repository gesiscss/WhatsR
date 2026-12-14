test_that("Unicode records retain hash keycap code points, status and ordering", {
  unicode <- c(
    paste("1F600 ; fully-qualified #", intToUtf8(0x1F600), "E1.0 grinning face"),
    paste("0023 FE0F 20E3 ; fully-qualified #", intToUtf8(c(0x23, 0xFE0F, 0x20E3)),
          "E0.6 keycap: #"),
    paste("0023 20E3 ; unqualified #", intToUtf8(c(0x23, 0x20E3)), "E0.6 keycap: #")
  )
  source <- textConnection(c(unicode[1], "  # a comment", "", unicode[2:3]))
  on.exit(close(source))
  result <- download_emoji(source)

  expect_named(result, c("R.native", "Desc", "Bytestring", "status", "OriginalOrder"))
  expect_equal(nrow(result), 10)
  index <- match(c("1F600", "0023 FE0F 20E3", "0023 20E3"), result$Bytestring)
  expect_false(anyNA(index))
  expect_identical(result$R.native[index],
                   c(intToUtf8(0x1F600), intToUtf8(c(0x23, 0xFE0F, 0x20E3)),
                     intToUtf8(c(0x23, 0x20E3))))
  expect_identical(result$status[index], c("fully-qualified", "fully-qualified", "unqualified"))
  expect_equal(result$OriginalOrder[index], 1:3)
  expect_identical(result$Desc[index], c("Grinning_Face", "Keycap:_#", "Keycap:_#"))
  expect_true(all(diff(nchar(result$R.native, type = "chars")) <= 0))
})

test_that("emoji input limits handle skipped lines and empty selections", {
  file <- tempfile()
  on.exit(unlink(file))
  writeLines(c("skip this line", "# header",
              paste("1F600 ; fully-qualified #", intToUtf8(0x1F600), "E1.0 grinning face")),
             file, useBytes = TRUE)
  expect_true("1F600" %in% download_emoji(file, delete_header = 1)$Bytestring)
  expect_error(download_emoji(file, delete_header = 1, nlines = 2), "No Unicode emoji entries")
  expect_error(download_emoji(file, nlines = 0), "No Unicode emoji entries")
  expect_error(download_emoji(file), "invalid Unicode emoji entry")
})

test_that("WhatsApp-only aliases and historical rings are available after a refresh", {
  points <- list(
    c(0x1F1FD, 0x1F1EA), c(0x1F1FD, 0x1F1F8), c(0x1F1FD, 0x1F1FC),
    c(0x1F1FD, 0x1F1F9), c(rep(c(0x25EF, 0x200D), 4L), 0x25EF)
  )
  glyphs <- vapply(points, intToUtf8, character(1L))
  descriptions <- c("Flag:_England", "Flag:_Scotland", "Flag:_Wales",
                    "Flag_for_Texas_(US-TX)", "Olympic_Rings")
  con <- textConnection(paste("1F600 ; fully-qualified #", intToUtf8(0x1F600),
                              "E1.0 grinning face"))
  on.exit(close(con))
  downloaded <- download_emoji(con)
  bundled <- utils::read.csv(
    system.file("extdata", "parser", "EmojiDictionary.csv", package = "WhatsR"),
    fileEncoding = "UTF-8", colClasses = "character"
  )
  for (dict in list(downloaded, bundled)) {
    rows <- match(glyphs, dict$R.native)
    expect_false(anyNA(rows))
    expect_identical(dict$Desc[rows], descriptions)
    expect_true(all(diff(nchar(dict$R.native, type = "chars")) <= 0L))
  }

  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  expected <- c(intToUtf8(0x1F600), glyphs, intToUtf8(0x1FA80), glyphs[5L])
  labels <- c("Grinning_Face", descriptions, "Yo-Yo", "Olympic_Rings")
  headers <- c("1/29/26, 13:15 - Alex: ", "[1/29/26, 13:15:00] Alex: ")
  for (header in headers) {
    writeLines(paste0(header, paste0(expected, collapse = "")), path, useBytes = TRUE)
    chat <- parse_chat(path, anonymize = FALSE)
    expect_identical(chat$Emoji[[1L]], expected)
    expect_identical(chat$EmojiDescriptions[[1L]], labels)
  }
})
