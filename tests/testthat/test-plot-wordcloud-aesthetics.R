wordcloud_chart_chat <- function() {
  chat <- data.frame(Sender = c('Bob','Alice','Bob','Alice'),
    DateTime = as.POSIXct(c('2024-01-01 01:00','2024-01-01 04:00','2024-01-02 10:00','2024-01-03 13:00'),tz='UTC'))
  chat$TokVec <- list(c('quokka','quokka','science'),c('science','report'),c('quokka','report'),c('report','science'))
  chat
}
test_that('single wordcloud retains all tokens with clear frequency and UTC context', {
  chat <- wordcloud_chart_chat()
  p <- plot_wordcloud(chat,min_occur=1,remove_stops=FALSE)
  expect_equal(nrow(p$data),3)
  expect_equal(sum(p$data$freq),9)
  expect_match(p$labels$subtitle,'UTC')
  expect_match(p$labels$caption,'at least 1')
  expect_identical(p$theme$legend.position,'none')
  expect_gt(as.numeric(p$theme$plot.margin[4]),0)
  expect_gt(nrow(ggplot2::ggplot_build(p)$data[[1]]),0)
})
test_that('comparison wordcloud gives every sender a consistent identity colour', {
  chat <- wordcloud_chart_chat()
  p <- plot_wordcloud(chat,comparison=TRUE,min_occur=1,remove_stops=FALSE)
  single_sender <- plot_wordcloud(chat,names='Bob',comparison=TRUE,min_occur=1,remove_stops=FALSE)
  palette <- stats::setNames(grDevices::hcl.colors(2,'Dark 3'),c('Alice','Bob'))
  expect_identical(ggplot2::ggplot_build(p)$plot$scales$get_scales('colour')$map('Bob'),palette[['Bob']])
  expect_identical(ggplot2::ggplot_build(single_sender)$plot$scales$get_scales('colour')$map('Bob'),palette[['Bob']])
  expect_identical(p$theme$legend.position,'none')
  expect_setequal(as.character(p$data$sender),c('Alice','Bob'))
  expect_equal(sum(p$data$freq),9)
  expect_gt(nrow(ggplot2::ggplot_build(p)$data[[1]]),0)
})

test_that('wordcloud display limits are explicit without truncating return_data', {
  chat <- wordcloud_chart_chat()
  single <- plot_wordcloud(chat,min_occur=1,remove_stops=FALSE,max_words=1)
  single_raw <- plot_wordcloud(chat,min_occur=1,remove_stops=FALSE,max_words=1,return_data=TRUE)
  expect_equal(nrow(single$data),1)
  expect_equal(nrow(single_raw),3)
  expect_match(single$labels$caption,'full frequencies')
  comparison <- plot_wordcloud(chat,comparison=TRUE,min_occur=1,
                                remove_stops=FALSE,max_words_per_sender=1)
  comparison_raw <- plot_wordcloud(chat,comparison=TRUE,min_occur=1,
                                    remove_stops=FALSE,max_words_per_sender=1,return_data=TRUE)
  expect_equal(nrow(comparison$data),2)
  expect_gt(nrow(comparison_raw),nrow(comparison$data))
  expect_equal(sum(comparison_raw$freq),9)
  expect_match(comparison$labels$caption,'full frequencies')
  expect_equal(comparison$facet$params$ncol,2)
})
