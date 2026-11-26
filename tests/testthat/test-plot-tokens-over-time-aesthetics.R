test_that("token timeline retains temporal groups with compact UTC labeling", {
  chat <- data.frame(Sender=c("Bob","Alice","Bob"), Sender_anon=c("B","A","B"), DateTime=as.POSIXct(c("2024-01-01 12:00","2024-01-02 13:00","2024-01-03 14:00"),tz="UTC"), TokCount=c(2,3,4), TimeOrder=1:3)
  for (mode in c("year","day","hour")) {
    p <- plot_tokens_over_time(chat, plot=mode)
    expect_match(p$labels$subtitle,"UTC",info=mode)
    expect_true(inherits(p$layers[[1]]$geom,"GeomBar"),info=mode)
    expect_false(inherits(p$coordinates,"CoordFlip"), info=mode)
    expect_equal(sum(p$data$TokCount),9,info=mode)
  }
  full <- plot_tokens_over_time(chat,plot="alltime",names_col="Sender_anon")
  subset <- plot_tokens_over_time(chat,plot="alltime",names_col="Sender_anon",names="B")
  expect_equal(full$scales$get_scales("fill")$palette(2)[[2]],subset$scales$get_scales("fill")$palette(2)[[2]])
  expect_s3_class(full$layers[[1]]$geom, "GeomArea")
  expect_equal(sum(full$data$Tokens), 9)
  expect_equal(sum(plot_tokens_over_time(chat,plot="alltime",return_data=TRUE)$TokCount), 9)
})

test_that("alltime uses non-cumulative daily, weekly or monthly sender panels", {
  chat <- data.frame(Sender = c("Alice", "Bob", "Alice"),
    DateTime = as.POSIXct(c("2020-01-01", "2020-01-02", "2024-01-01"), tz="UTC"),
    TokCount = c(2, 3, 4), TimeOrder = 1:3)
  monthly <- plot_tokens_over_time(chat, plot = "alltime")
  expect_s3_class(monthly$facet, "FacetWrap")
  expect_match(monthly$labels$y, "month")
  expect_equal(sum(monthly$data$Tokens), 9)
  expect_true(any(monthly$data$Tokens == 0))
  chat$DateTime[3] <- as.POSIXct("2020-04-01", tz="UTC")
  weekly <- plot_tokens_over_time(chat, plot = "alltime")
  expect_match(weekly$labels$y, "week")
  chat$DateTime[3] <- as.POSIXct("2020-01-03", tz="UTC")
  daily <- plot_tokens_over_time(chat, plot = "alltime")
  expect_match(daily$labels$y, "day")
})

test_that("token heatmap uses sparse aligned ticks and distinguishes empty cells", {
  chat <- data.frame(Sender="Alice", DateTime=as.POSIXct("2024-01-01 12:00",tz="UTC"), TokCount=0, TimeOrder=1)
  p <- plot_tokens_over_time(chat,plot="heatmap")
  expect_equal(p$scales$get_scales("x")$breaks,seq(0,22,by=2))
  expect_match(p$labels$caption,"blank",ignore.case=TRUE)
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),1)
  expect_equal(plot_tokens_over_time(chat,plot="heatmap",return_data=TRUE)[["Number of Tokens"]],0)
})
