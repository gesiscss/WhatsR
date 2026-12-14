emoji_chart_chat <- function() {
  chat <- data.frame(Sender = c('Bob','Alice','Bob','Alice'),
    DateTime = as.POSIXct(c('2024-01-01 01:00','2024-01-01 04:00','2024-01-02 10:00','2024-01-03 13:00'),tz='UTC'))
  chat$Emoji <- as.list(c('😀','❤️','😀','👍'))
  chat$EmojiDescriptions <- as.list(c('Grinning_Face','Red_Heart','Grinning_Face','Thumbs_Up'))
  chat
}
test_that('emoji ranking retains every category and labels without redundant legend', {
  with_emoji_device({
    chat <- emoji_chart_chat()
    p <- plot_emoji(chat,plot='bar',font_family='sans',emoji_size=4)
    expect_s3_class(p$coordinates,'CoordFlip')
    expect_null(p$scales$get_scales('x')$breaks)
    expect_true(all(nzchar(p$data$Glyph)))
    expect_identical(p$theme$legend.position,'none')
    expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),3)
    expect_match(p$labels$subtitle,'UTC')
    expect_equal(sum(plot_emoji(chat,plot='bar',return_data=TRUE,font_family='sans',emoji_size=4)$Freq),4)
  })
})
test_that('emoji grouped bars place glyphs above the sender bars', {
  with_emoji_device({
    p <- plot_emoji(emoji_chart_chat(),plot='splitbar',font_family='sans',emoji_size=4)
    expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),3)
    built <- ggplot2::ggplot_build(p)$data
    expect_equal(built[[1]]$x, built[[2]]$x)
    expect_equal(built[[1]]$ymax, built[[2]]$y)
    expect_identical(p$theme$legend.position, "none")
    expect_equal(sum(p$data$n),4)
  })
})

test_that('dense emoji split bars keep the highest ranks and return full counts', {
  with_emoji_device({
    chat <- emoji_chart_chat()
    p <- plot_emoji(chat,plot='splitbar',max_categories=1,font_family='sans',emoji_size=4)
    raw <- plot_emoji(chat,plot='splitbar',max_categories=1,return_data=TRUE,font_family='sans',emoji_size=4)
    expect_identical(as.character(p$data$Emoji), 'Grinning_Face')
    expect_equal(sum(p$data$n), 2)
    expect_equal(sum(raw$n), 4)
    expect_equal(length(unique(raw$Emoji)),3)
    expect_null(p$labels$caption)
  })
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
  expect_null(p$labels$caption)
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]),4)
})
