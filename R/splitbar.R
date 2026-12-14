splitbar_top <- function(plot, min_occur, max_categories, top) {
  if (!is.null(top) && !is.null(max_categories)) {
    stop("Use either top or max_categories.", call. = FALSE)
  }
  if (is.null(top)) top <- max_categories
  if (is.null(top)) return(NULL)

  if (!is.numeric(top) || length(top) != 1L || !is.finite(top) ||
      top < 1 || top != floor(top)) {
    stop("top must be a positive whole number.", call. = FALSE)
  }
  if (!identical(plot, "splitbar") && is.null(max_categories)) {
    stop("top is only available for splitbar plots.", call. = FALSE)
  }
  if (identical(plot, "splitbar") && min_occur > 1) {
    stop("Use either top or min_occur greater than 1.", call. = FALSE)
  }
  top
}

splitbar_layout <- function(counts, category, count, top) {
  senders <- sort(unique(as.character(counts$Sender)))
  categories <- as.character(counts[[category]])
  totals <- tapply(counts[[count]], categories, sum)
  ranked <- names(totals)[order(-totals, names(totals))]
  shown <- if (is.null(top)) ranked else utils::head(ranked, min(top, length(ranked)))
  displayed <- counts[categories %in% shown, , drop = FALSE]
  displayed[[category]] <- factor(displayed[[category]], levels = shown)

  # Reserve each category's slot within every sender group, even when absent.
  slot_width <- 0.8 / length(shown)
  displayed$SplitX <- match(displayed$Sender, senders) +
    (as.integer(displayed[[category]]) - (length(shown) + 1) / 2) * slot_width

  list(data = displayed, senders = senders, width = slot_width * 0.9)
}

splitbar_sender_scale <- function(layout) {
  scale_x_continuous(breaks = seq_along(layout$senders), labels = layout$senders,
                     limits = c(0.5, length(layout$senders) + 0.5),
                     expand = expansion(mult = 0),
                     guide = whatsR_axis_guide(layout$senders))
}
