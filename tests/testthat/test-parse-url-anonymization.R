test_that("anonymized chat URLs contain only domains and preserve message alignment", {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  first <- c("https://alice:secret@Example.org:8443/private?token=abc#section",
             "www.example.net/path")
  second <- c("https://query.example?token=secret", "https://fragment.example#private")
  writeLines(c(
    paste("[01-29-2018, 23:33:00] Alice:", paste(first, collapse = " ")),
    paste("[01-29-2018, 23:34:00] Bob:", paste(second, collapse = " ")),
    "[01-29-2018, 23:35:00] Alice: No link here",
    "[01-29-2018, 23:36:00] Bob: Internal links https://192.0.2.1/path https://[2001:db8::1]:8080/path"
  ), path)

  parse <- function(anonymize) parse_chat(path, os = "ios", language = "english", anonymize = anonymize)
  anonymous <- parse(TRUE)
  both <- parse("add")
  original <- parse(FALSE)
  expected <- list(c("example.org", "example.net"), c("query.example", "fragment.example"),
                   NA_character_, c(NA_character_, NA_character_))

  expect_identical(unclass(anonymous$URL), expected)
  expect_identical(unclass(both$URL_anon), expected)
  expect_identical(both$URL, original$URL)
  expect_identical(original$URL[[1]], first)
  expect_identical(original$URL[[2]], second)

  links <- plot_links(anonymous, return_data = TRUE)
  expect_setequal(as.character(links$Links), unlist(expected[1:2]))
  expect_equal(sum(links$Freq), 4)
  selected <- plot_links(anonymous, link_vec = first[1], return_data = TRUE)
  expect_identical(as.character(selected$Links), "example.org")
  expect_equal(selected$Freq, 1)
})

test_that("anonymized domains use ICANN suffixes and remove private account labels", {
  urls <- c("https://a.b.Alice.Example.CO.UK:443/name?q=123", "https://co.uk/",
            "https://alice.github.io/project", "https://user.blogspot.com/",
            "https://alice.example.org/personal", "https://alice.example.com.au/",
            "https://alice.example.公司.cn", "https://alice.example.xn--55qx5d.cn",
            "https://alice.school.example.ck", "https://alice.www.ck", "https://example.ck",
            "https://alice.city.kawasaki.jp", "https://alice.example.invalid", NA_character_)
  expected <- c("example.co.uk", NA, "github.io", "blogspot.com", "example.org",
                "example.com.au", "example.公司.cn", "example.xn--55qx5d.cn",
                "school.example.ck", "www.ck", NA, "city.kawasaki.jp", "example.invalid", NA)
  expect_identical(anonymize_url_domains(urls), expected)
  expect_identical(anonymize_url_domains(expected), expected)
})

test_that("anonymous views also shorten hostnames from older parsed chats", {
  path <- system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR")
  chat <- readRDS(path)
  row <- which(!is_chat_system_message(chat))[1L]
  chat$URL_anon[[row]] <- c("alice.example.co.uk", "alice.github.io")
  private <- chat_explorer_view(chat, "anonymous")
  expect_identical(private$URL[[row]], c("example.co.uk", "github.io"))
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  export_chat_html(chat[row, , drop = FALSE], file, anonymize = TRUE)
  html <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "example.co.uk", fixed = TRUE)
  expect_match(html, "github.io", fixed = TRUE)
  expect_false(grepl("alice.", html, fixed = TRUE))
})

test_that("URL anonymization drops invalid authorities and strips private suffixes", {
  url <- c("https://example.org\\private", "https://example.org%2Fprivate",
           "https://example.org:invalid", "https://localhost/private",
           "https://token@example.org.:443?secret", "https://例子.example/private")
  expect_identical(anonymize_url_domains(url),
                   c("example.org", NA, NA, NA, "example.org", "例子.example"))
})
