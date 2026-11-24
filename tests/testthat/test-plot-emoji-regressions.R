test_that("emoji plotting restores dplyr options when it errors", {
  original <- getOption("dplyr.summarise.inform")
  on.exit(options(dplyr.summarise.inform = original), add = TRUE)
  options(dplyr.summarise.inform = TRUE)
  chat <- data.frame(Sender = "Alice", DateTime = as.POSIXct(NA, tz = "UTC"))
  suppressWarnings(expect_error(plot_emoji(chat)))
  expect_identical(getOption("dplyr.summarise.inform"), TRUE)
})
