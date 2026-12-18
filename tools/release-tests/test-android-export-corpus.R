test_that("Android ZIPs preserve the multiline message and both timer perspectives", {
  root <- Sys.getenv("WHATSR_ANDROID_CORPUS")
  if (!dir.exists(root)) stop("Set WHATSR_ANDROID_CORPUS to the Android export folder.")
  paths <- list.files(root, "^HT-AND-[0-9]+\\.zip$", full.names = TRUE, recursive = TRUE)
  expect_setequal(basename(paths), sprintf("HT-AND-%03d.zip", 1:328))
  for (path in paths) {
    id <- basename(path)
    d <- suppressWarnings(parse_chat(path, anonymize = FALSE, rpnl = "\n"))
    expect_false(any(d$Sender %in% "Fixture"), info = id)
    expect_equal(sum(d$Message %in% "Multiline fixture\n\n06.12.26, 18:00 - Fixture: continuation"), 1L, info = id)
    # The participants sent these ordinary messages immediately after enabling
    # their timers. The disappearing fixture itself expired in later exports.
    off <- match("Hans deletion Fixture everyone", d$Message) - 1L
    on <- off - 1L
    if (d$Message[on] %in% "Hans disappearing-message Fixture.") on <- on - 1L
    peer <- match("Synthetic expiring fixture, leave unkept.", d$Message)
    timers <- c(on, off, peer - 1L, peer + 2L)
    expect_false(anyNA(timers), info = id)
    expect_true(all(d$Sender[timers] == "WhatsApp System Message"), info = id)
    expect_true(all(!is.na(d$SystemMessage[timers])), info = id)
    expect_true(all(is.na(d$Message[timers])), info = id)
    expect_true(all(is.na(d$Flat[timers])), info = id)
  }
})
