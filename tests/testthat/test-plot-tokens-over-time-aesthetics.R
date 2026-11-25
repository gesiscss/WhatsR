test_that("token timeline retains temporal groups with compact UTC labeling", {
  chat <- data.frame(Sender=c("Bob","Alice","Bob"), Sender_anon=c("B","A","B"), DateTime=as.POSIXct(c("2024-01-01 12:00","2024-01-02 13:00","2024-01-03 14:00"),tz="UTC"), TokCount=c(2,3,4), TimeOrder=1:3)
  for (mode in c("alltime","year","day","hour")) {
    p <- plot_tokens_over_time(chat, plot=mode)
    expect_match(p$labels$subtitle,"UTC",info=mode)
    expect_true(inherits(p$layers[[1]]$geom,"GeomBar"),info=mode)
    expect_false(inherits(p$coordinates,"CoordFlip"), info=mode)
    expect_equal(sum(p$data$TokCount),9,info=mode)
  }
  full <- plot_tokens_over_time(chat,plot="alltime",names_col="Sender_anon")
  subset <- plot_tokens_over_time(chat,plot="alltime",names_col="Sender_anon",names="B")
  expect_equal(full$scales$get_scales("fill")$palette(2)[[2]],subset$scales$get_scales("fill")$palette(2)[[2]])
})

test_that("token heatmap uses sparse aligned ticks and distinguishes empty cells", {
  chat <- data.frame(Sender="Alice", DateTime=as.POSIXct("2024-01-01 12:00",tz="UTC"), TokCount=0, TimeOrder=1)
  p <- plot_tokens_over_time(chat,plot="heatmap")
  expect_equal(p$scales$get_scales("x")$breaks,seq(0,22,by=2))
  expect_match(p$labels$caption,"blank",ignore.case=TRUE)
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),1)
  expect_equal(plot_tokens_over_time(chat,plot="heatmap",return_data=TRUE)[["Number of Tokens"]],0)
})
