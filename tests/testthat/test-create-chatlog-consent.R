test_that("synthetic consent messages work with Android and iOS consent filtering", {
  consent <- "I consent to this chat analysis."

  for (os in c("android", "ios")) {
    set.seed(49)
    ordinary <- create_chatlog(n_chatters = 5, os = os, language = "english", path = NA)
    set.seed(49)
    messages <- create_chatlog(n_chatters = 5, os = os, language = "english", path = NA,
                               consent = consent, n_consent = 3)
    expect_length(messages, length(ordinary))
    expect_equal(sum(messages != ordinary), 3L)

    path <- tempfile(fileext = ".txt")
    writeLines(enc2utf8(messages), path, useBytes = TRUE)
    full <- parse_chat(path, os = os, language = "english", anonymize = FALSE)
    filtered <- parse_chat(path, os = os, language = "english", anonymize = FALSE, consent = consent)
    unlink(path)

    consent_rows <- which(full$Message == consent)
    consenting <- as.character(full$Sender[consent_rows])
    expect_length(consenting, 3L)
    expect_length(unique(consenting), 3L)
    system_sender <- "WhatsApp System Message"
    expect_false(any(consenting == system_sender))
    expect_true(all(is.na(full$SystemMessage[consent_rows])))
    expect_gt(length(unique(full$Sender[full$Sender != system_sender])), 3L)
    expected <- full$Sender %in% c(consenting, system_sender)
    expect_identical(as.character(filtered$Sender), as.character(full$Sender[expected]))
    expect_identical(filtered$Message, full$Message[expected])
  }
})

test_that("synthetic consent requires a single exact message", {
  for (invalid in list("", " leading space", "first\nsecond", c("one", "two"), TRUE)) {
    expect_error(create_chatlog(path = NA, consent = invalid), "'consent' must be NA")
  }
})

test_that("synthetic consent accepts zero and validates the participant count", {
  consent <- "I consent to this chat analysis."
  set.seed(49)
  ordinary <- create_chatlog(path = NA)
  set.seed(49)
  expect_identical(create_chatlog(path = NA, consent = consent, n_consent = 0), ordinary)
  for (invalid in list(-1, 1.5, 3, NA, Inf, c(1, 2))) {
    expect_error(create_chatlog(path = NA, consent = consent, n_consent = invalid),
                 "'n_consent' must be a whole number")
  }
})

test_that("all selected chatters can consent even if ordinary rows repeat senders", {
  set.seed(49)
  consent <- "I consent to this chat analysis."
  messages <- create_chatlog(n_chatters = 50, path = NA, consent = consent, n_consent = 50)
  consent_posts <- messages[endsWith(messages, paste0(": ", consent))]
  expect_length(consent_posts, 50L)
  expect_length(unique(sub("^.* - ", "", consent_posts)), 50L)
})
