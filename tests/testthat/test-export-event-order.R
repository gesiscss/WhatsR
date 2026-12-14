test_that("cropped group exports classify notices after other messages and in a new order", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  fixtures <- c(android = "group-android-de.txt", ios = "group-ios-ur.txt")
  for (os in names(fixtures)) {
    file <- test_path("fixtures", "chats", fixtures[[os]])
    text <- readChar(file, file.info(file)$size, useBytes = TRUE)
    Encoding(text) <- "UTF-8"
    end <- if (os == "ios") "\r\n" else "\n"
    records <- strsplit(text, end, fixed = TRUE)[[1L]]
    if (os == "android") {
      # Keep the original creation and rename records out of the crop.
      # The poll contains multiple physical lines, so keep its body intact.
      records <- c(records[4:5], paste(records[6:9], collapse = end), records[10L])
      is_notice <- c(TRUE, TRUE, FALSE, TRUE)
    } else {
      # The CRLF export keeps the multiline poll inside a single record.
      records <- records[c(4:8, 10:12, 14)]
      is_notice <- c(rep(TRUE, 4L), FALSE, rep(TRUE, 3L), FALSE)
    }
    write_export <- function(lines) {
      con <- file(path, "wb")
      on.exit(close(con))
      writeLines(lines, con, sep = end, useBytes = TRUE)
    }
    write_export(records)
    expected <- parse_chat(path, anonymize = FALSE, date_order = "dmy", rpnl = "\n")
    expect_identical(!is.na(expected$SystemMessage), is_notice, info = os)

    i <- rev(seq_along(records))
    ordinary <- records[which(!is_notice)[1L]]
    offset <- 30L
    write_export(c(rep(ordinary, offset), records[i]))
    actual <- parse_chat(path, anonymize = FALSE, date_order = "dmy", rpnl = "\n")
    expect_equal(nrow(actual), length(records) + offset, info = os)
    expect_true(all(is.na(actual$SystemMessage[seq_len(offset)])), info = os)
    for (field in c("Sender", "DateTime", "SystemMessage", "Message", "Media", "Location")) {
      expect_identical(actual[[field]][offset + seq_along(records)], expected[[field]][i],
                       info = paste(os, field))
    }
    expect_identical(attr(actual, "language"), attr(expected, "language"), info = os)
  }
})
