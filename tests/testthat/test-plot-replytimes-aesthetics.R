reply_chart_chat <- function() {
  chat <- data.frame(Sender = c('Bob','Alice','Bob','Alice','Bob'),
    DateTime = as.POSIXct(c('2024-01-01 01:00','2024-01-01 01:02','2024-01-02 10:00','2024-01-02 10:04','2024-01-03 17:00'),tz='UTC'),TimeOrder=1:5)
  chat
}
test_that('reply and reaction boxes retain logarithmic measures without duplicate sender legend', {
  chat <- reply_chart_chat()
  for (type in c('replytime','reactiontime')) {
    p <- plot_replytimes(chat,plot='box',type=type)
    expect_s3_class(p$coordinates,'CoordFlip')
    expect_identical(p$theme$legend.position,'none')
    expect_match(p$labels$y,'log\\(minutes \\+ 1\\)')
    expect_match(p$labels$subtitle,'UTC')
    expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),2)
  }
  expect_equal(plot_replytimes(chat,plot='box',return_data=TRUE)$ReactionTime[2],2)
})
test_that('reply heatmaps identify measure and preserve sparse hour centers', {
  chat <- reply_chart_chat()
  for (type in c('replytime','reactiontime')) {
    p <- plot_replytimes(chat,plot='heatmap',type=type)
    expect_match(p$labels$title,if (type=='replytime') 'Reply' else 'Reaction')
    expect_equal(p$scales$get_scales('x')$breaks,seq(0,22,by=2))
    expect_match(p$labels$caption,'Blank')
    expect_identical(p$scales$get_scales('fill')$name,'Median (minutes)')
    expect_gt(nrow(ggplot2::ggplot_build(p)$data[[1]]),0)
  }
})
