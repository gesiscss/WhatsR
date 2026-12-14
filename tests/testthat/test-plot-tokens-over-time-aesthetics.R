test_that("token timeline retains temporal groups with compact UTC labeling", {
  chat <- data.frame(Sender=c("Bob","Alice","Bob"), Sender_anon=c("B","A","B"), DateTime=as.POSIXct(c("2024-01-01 12:00","2024-01-02 13:00","2024-01-03 14:00"),tz="UTC"), TokCount=c(2,3,4), TimeOrder=1:3)
  for (mode in c("year","month","day","hour")) {
    p <- plot_tokens_over_time(chat, plot=mode)
    expect_match(p$labels$subtitle,"UTC",info=mode)
    expect_s3_class(p$layers[[1]]$position, "PositionDodge")
    expect_false(anyDuplicated(p$data[c("Period", "Sender")]) > 0)
    expect_false(inherits(p$coordinates,"CoordFlip"), info=mode)
    expect_equal(sum(p$data$TokCount),9,info=mode)
  }
  full <- plot_tokens_over_time(chat,plot="alltime",names_col="Sender_anon")
  subset <- plot_tokens_over_time(chat,plot="alltime",names_col="Sender_anon",names="B")
  expect_equal(full$scales$get_scales("colour")$palette(2)[[2]],subset$scales$get_scales("colour")$palette(2)[[2]])
  expect_s3_class(full$layers[[1]]$geom, "GeomPoint")
  expect_equal(sum(full$data$TokCount), 9)
  expect_equal(sum(plot_tokens_over_time(chat,plot="alltime",return_data=TRUE)$TokCount), 9)
})

test_that("alltime plots each measured message without binning or interpolation", {
  chat <- data.frame(Sender = c("Alice", "Bob", "Alice", "Alice", "Alice"),
    DateTime = as.POSIXct(c("2020-01-01", "2020-01-02", "2024-01-01",
                            "2024-01-01", "2024-01-02"), tz = "UTC"),
    TokCount = c(2, 3, 4, 0, NA))
  p <- plot_tokens_over_time(chat, plot = "alltime")
  expect_s3_class(p$facet, "FacetWrap")
  expect_s3_class(p$layers[[1]]$geom, "GeomPoint")
  expect_identical(p$data$DateTime, chat$DateTime[1:4])
  expect_identical(p$data$TokCount, chat$TokCount[1:4])
  expect_null(p$labels$caption)
})

test_that("default cumsum accumulates each selected sender independently", {
  chat <- data.frame(Sender = c("Alice", "Bob", "Alice", "Alice", "Alice",
                                "WhatsApp System Message"),
    Sender_anon = c("A", "B", "A", "A", "A", "System"),
    DateTime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + c(60, 120, 0, 120, 120, 120),
    TokCount = c(1, 3, 10, NA, 4, 99))
  p <- plot_tokens_over_time(chat, names = c("A", "B", "System"), names_col = "Sender_anon",
                             starttime = "2024-01-01 12:01", exclude_sm = TRUE)
  expect_s3_class(p$layers[[1]]$geom, "GeomStep")
  expect_identical(p$data$total, c(1, 3, 5))
  expect_identical(as.character(p$data$Sender), c("A", "B", "A"))
  expect_null(p$labels$caption)
  raw <- plot_tokens_over_time(chat, plot = "cumsum", return_data = TRUE,
                               starttime = "2024-01-01 12:01", exclude_sm = TRUE)
  expect_identical(raw$total, c(1, 3, 1, 5))
})

test_that("token heatmap uses sparse aligned ticks and distinguishes empty cells", {
  chat <- data.frame(Sender="Alice", DateTime=as.POSIXct("2024-01-01 12:00",tz="UTC"), TokCount=0, TimeOrder=1)
  p <- plot_tokens_over_time(chat,plot="heatmap")
  expect_equal(p$scales$get_scales("x")$breaks,seq(0,22,by=2))
  expect_null(p$labels$caption)
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),1)
  expect_equal(plot_tokens_over_time(chat,plot="heatmap",return_data=TRUE)[["Number of Tokens"]],0)
})

test_that("month comparisons pool each sender's calendar months across years", {
  chat <- data.frame(
    Sender = c("Alice", "Alice", "Bob", "Alice"),
    DateTime = as.POSIXct(c("2022-01-01", "2024-01-31", "2024-01-10", "2024-02-01"), tz = "UTC"),
    TokCount = c(2, 3, 4, 8)
  )
  p <- plot_tokens_over_time(chat, plot = "month")
  january <- p$data[p$data$Period == "January", ]
  expect_equal(january$TokCount[as.character(january$Sender) == "Alice"], 5)
  expect_equal(january$TokCount[as.character(january$Sender) == "Bob"], 4)
  expect_identical(levels(p$data$Period), month.name)
  expect_equal(p$scales$get_scales("x")$guide$params$angle, 45)
})
