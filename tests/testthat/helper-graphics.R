with_emoji_device <- function(code) {
  directory <- tempfile("whatsr-emoji-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE, after = TRUE)
  ragg::agg_png(file.path(directory, "plot-%03d.png"), width = 800, height = 600, res = 150)
  device <- grDevices::dev.cur()
  on.exit({
    if (device %in% grDevices::dev.list()) grDevices::dev.off(device)
  }, add = TRUE, after = FALSE)
  force(code)
}
