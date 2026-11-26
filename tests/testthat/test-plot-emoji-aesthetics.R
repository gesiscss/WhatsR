emoji_chart_chat <- function() {
  chat <- data.frame(Sender = c('Bob','Alice','Bob','Alice'),
    DateTime = as.POSIXct(c('2024-01-01 01:00','2024-01-01 04:00','2024-01-02 10:00','2024-01-03 13:00'),tz='UTC'))
  chat$Emoji <- as.list(c('😀','❤️','😀','👍'))
  chat$EmojiDescriptions <- as.list(c('Grinning_Face','Red_Heart','Grinning_Face','Thumbs_Up'))
  chat
}
test_that('emoji ranking retains every category and labels without redundant legend', {
  chat <- emoji_chart_chat()
  p <- plot_emoji(chat,plot='bar',font_family='sans',emoji_size=4)
  expect_s3_class(p$coordinates,'CoordFlip')
  expect_identical(p$theme$legend.position,'none')
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),3)
  expect_match(p$labels$subtitle,'UTC')
  expect_equal(sum(plot_emoji(chat,plot='bar',return_data=TRUE,font_family='sans',emoji_size=4)$Freq),4)
})
test_that('emoji grouped bars retain per-sender counts with a named legend', {
  p <- plot_emoji(emoji_chart_chat(),plot='splitbar',font_family='sans',emoji_size=4)
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),3)
  expect_identical(p$scales$get_scales('fill')$name,'Emoji')
  expect_equal(sum(p$data$n),4)
})

test_that('dense emoji split bars keep full data while grouping lower ranks visibly', {
  chat <- emoji_chart_chat()
  p <- plot_emoji(chat,plot='splitbar',max_categories=1,font_family='sans',emoji_size=4)
  raw <- plot_emoji(chat,plot='splitbar',max_categories=1,return_data=TRUE,font_family='sans',emoji_size=4)
  expect_s3_class(p$coordinates,'CoordFlip')
  expect_setequal(as.character(p$data$Emoji),c('Grinning_Face','Other'))
  expect_equal(sum(p$data$n),sum(raw$n))
  expect_equal(length(unique(raw$Emoji)),3)
  expect_match(p$labels$caption,'Other')
})
test_that('cumulative emoji are discrete steps with stable sender colours', {
  chat <- emoji_chart_chat()
  full <- plot_emoji(chat,plot='cumsum')
  subset <- plot_emoji(chat,names='Bob',plot='cumsum')
  expect_s3_class(full$layers[[1]]$geom,'GeomStep')
  palette <- stats::setNames(grDevices::hcl.colors(2,'Dark 3'),c('Alice','Bob'))
  expect_identical(ggplot2::ggplot_build(full)$plot$scales$get_scales('colour')$map('Bob'),palette[['Bob']])
  expect_identical(ggplot2::ggplot_build(subset)$plot$scales$get_scales('colour')$map('Bob'),palette[['Bob']])
  expect_equal(sum(plot_emoji(chat,plot='cumsum',return_data=TRUE)$counter),4)
})
test_that('emoji heatmap is sparse with two-hour centered ticks', {
  p <- plot_emoji(emoji_chart_chat(),plot='heatmap')
  expect_equal(p$scales$get_scales('x')$breaks,seq(0,22,by=2))
  expect_match(p$labels$caption,'Blank')
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),4)
})
