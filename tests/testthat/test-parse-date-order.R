test_that("ambiguous dates warn once and use one date order for Android and iOS", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  for (os in c("android", "ios")) {
    dates <- c("1/12/18", "2/1/18")
    lines <- if (os == "ios") paste0("[", dates, ", 12:33:00] Alice: Hello") else
      paste0(dates, ", 12:33 - Alice: Hello")
    writeLines(lines, path)
    parse <- function(order = "auto") {
      parse_chat(path, os = os, language = "english", anonymize = FALSE, date_order = order)
    }

    warnings <- character()
    auto <- withCallingHandlers(parse(), warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    expect_length(warnings, 1)
    expect_match(warnings, 'Assuming day/month/year. Set date_order = "mdy"', fixed = TRUE)
    expect_identical(attr(auto, "ambiguous_dates"),
                     list(rows = 1:2, assumed = "dmy", alternative = "mdy"))
    expect_identical(as.character(auto$DateTime), c("2018-12-01 12:33:00", "2018-01-02 12:33:00"))
    expect_no_warning(us <- parse("mdy"))
    expect_identical(as.character(us$DateTime), c("2018-01-12 12:33:00", "2018-02-01 12:33:00"))
    expect_no_warning(eu <- parse("dmy"))
    expect_null(attr(us, "ambiguous_dates"))
    expect_null(attr(eu, "ambiguous_dates"))
    expect_identical(eu$DateTime, auto$DateTime)
  }
})

test_that("ambiguous dates refer only to affected rows after filtering", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  for (os in c("android", "ios")) {
    dates <- c("1/1/26", "1/2/26", "2/2/26", "1/2/26", "1/3/26")
    headers <- if (os == "ios") paste0("[", dates, ", 12:33:00] ") else
      paste0(dates, ", 12:33 - ")
    lines <- paste0(headers, c("Alice: Yes", "Bob: Hi", "Cara: OK", "Alice: Hi", "Bob: Bye"))
    writeLines(lines, path)
    parse <- function(...) suppressWarnings(parse_chat(path, ...))
    for (mode in list(FALSE, TRUE, "add")) {
      chat <- parse(anonymize = mode)
      expect_identical(attr(chat, "ambiguous_dates")$rows, c(2L, 4L, 5L))
      expect_null(attr(chat$DateTime, "ambiguous_dates"))
      filtered <- parse(anonymize = mode, consent = "Yes")
      expect_identical(attr(filtered, "ambiguous_dates"),
                       list(rows = 2L, assumed = "dmy", alternative = "mdy"))
      expect_null(attr(parse(anonymize = mode, consent = "OK"), "ambiguous_dates"))
      expect_null(attr(parse(anonymize = mode, consent = "Nobody"), "ambiguous_dates"))
    }
    chat <- parse(anonymize = FALSE)
    expect_identical(attr(tailor_chat(chat, names = "Bob"), "ambiguous_dates")$rows, 1:2)
    expect_null(attr(tailor_chat(chat, names = "Cara"), "ambiguous_dates"))

    # A single decisive date settles the order for the whole export.
    writeLines(c(lines, sub("1/1/26", "1/29/26", lines[1], fixed = TRUE)), path)
    expect_no_warning(clear <- parse_chat(path))
    expect_null(attr(clear, "ambiguous_dates"))
  }
})

test_that("automatic date order uses unambiguous timestamps anywhere in the export", {
  for (parser in list(parse_ios, parse_android)) {
    build <- function(dates) {
      headers <- if (identical(parser, parse_ios)) paste0("[", dates, ", 12:33:00] ") else
        paste0(dates, ", 12:33 - ")
      paste0(paste0(headers, "Alice: Hello", collapse = "\n"), "\n")
    }
    expect_no_warning(us <- parser(build(c("1/2/18", "1/29/18"))))
    expect_identical(as.character(us$DateTime), c("2018-01-02 12:33:00", "2018-01-29 12:33:00"))
    expect_no_warning(eu <- parser(build(c("1/2/18", "29/2/20"))))
    expect_identical(as.character(eu$DateTime), c("2018-02-01 12:33:00", "2020-02-29 12:33:00"))
    expect_no_warning(parser(build(c("1/1/18", "2/2/18"))))
    expect_error(parser(build(c("1/29/18", "29/1/18"))), "No single date order works")
    expect_error(parser(build("1/29/18"), date_order = "dmy"), 'invalid for date_order = "dmy"')
  }
})
