test_that("Android parsing keeps inline timestamps and the final character", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  quoted <- "Quoted 01/29/18, 12:40 - Carol: hello"
  lines <- c(paste("01/29/18, 12:33 - Alice:", quoted),
             "  01/29/18, 12:45 - Bob: Goodbye!")
  for (line_ending in c("\n", "\r\n")) {
    writeChar(paste(lines, collapse = line_ending), path, eos = NULL, useBytes = TRUE)
    parsed <- parse_chat(path, language = "english", anonymize = FALSE)
    expect_identical(attr(parsed, "detectedOS"), "android")
    expect_identical(as.character(parsed$Sender), c("Alice", "Bob"))
    expect_identical(parsed$Message, c(quoted, "Goodbye!"))
  }
})

test_that("Android auto detection handles a single message without a final newline", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeChar("01/29/18, 12:33 - Alice: Hello!", path, eos = NULL, useBytes = TRUE)
  parsed <- parse_chat(path, language = "english", anonymize = FALSE)
  expect_identical(attr(parsed, "detectedOS"), "android")
  expect_identical(parsed$Message, "Hello!")
})
