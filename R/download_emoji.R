#' @title Downloading the Unicode emoji dictionary
#'
#' @description Reads the Unicode emoji test data and adds the WhatsApp-specific
#' entries included with the package. The dictionary is ordered by the number
#' of characters in each emoji string, longest first.
#' @param unicode_page URL, local file path, or connection for a Unicode
#'   \code{emoji-test.txt} file.
#' @param delete_header Number of initial lines to skip, default 0. Comment and
#'   blank lines are skipped automatically.
#' @param nlines Number of source lines to read, including comments and blank
#'   lines. A negative integer reads the entire file. The selected lines must
#'   contain at least one emoji entry.
#' @export
#' @importFrom stringi stri_trans_totitle
#' @return A data frame with columns \code{R.native} (emoji glyph),
#'   \code{Desc} (description), \code{Bytestring} (hexadecimal Unicode code
#'   points), \code{status} (qualification), and \code{OriginalOrder} (position
#'   among the parsed Unicode entries before sorting). WhatsApp-specific
#'   additions have no original Unicode position.
#' @examples
#' \dontrun{
#' emoji_dictionary <- download_emoji()
#' }
download_emoji <- function(unicode_page = "https://www.unicode.org/Public/emoji/latest/emoji-test.txt",
                           delete_header = 0L,
                           nlines = -1L) {
  if (!is.numeric(delete_header) || length(delete_header) != 1L ||
      !is.finite(delete_header) || delete_header < 0 || delete_header != floor(delete_header)) {
    stop("'delete_header' must be a nonnegative whole number.", call. = FALSE)
  }
  if (!is.numeric(nlines) || length(nlines) != 1L || !is.finite(nlines) ||
      nlines != floor(nlines) || abs(nlines) > .Machine$integer.max) {
    stop("'nlines' must be a whole number.", call. = FALSE)
  }

  lines <- readLines(unicode_page, n = nlines, encoding = "UTF-8")
  lines <- trimws(lines[seq_along(lines) > delete_header])
  entries <- lines[nzchar(lines) & !startsWith(lines, "#")]
  if (!length(entries)) {
    stop("No Unicode emoji entries found in the selected lines. Check 'nlines' and 'delete_header'.",
         call. = FALSE)
  }

  # Match the comment delimiter once. A hash can occur in the glyph and name.
  pattern <- paste0(
    "^([0-9A-F]{2,6}(?:[ \t]+[0-9A-F]{2,6})*)\\s*;",
    "\\s*([a-z-]+)\\s*#\\s*(\\S+)\\s+E[0-9]+(?:\\.[0-9]+)+\\s+(.+)$"
  )
  fields <- stringi::stri_match_first_regex(entries, pattern)
  if (anyNA(fields[, 1L])) {
    stop("The selected lines contain an invalid Unicode emoji entry.", call. = FALSE)
  }

  description <- gsub(" ", "_", stri_trans_totitle(fields[, 5L]), fixed = TRUE)
  description[description == "Grinning_Face_With_Smiling_Eyes"] <- "Grinning_Face_with_Smiling_Eyes"
  dictionary <- data.frame(
    R.native = fields[, 4L],
    Desc = description,
    Bytestring = gsub("[ \t]+", " ", fields[, 2L]),
    status = fields[, 3L],
    OriginalOrder = seq_len(nrow(fields)),
    stringsAsFactors = FALSE
  )

  # The first two manual rows were workarounds for parsing Unicode hash keycaps.
  additions <- readRDS(system.file("ManualEmojiAddtions.rds", package = "WhatsR"))[3:4, ]
  dictionary <- rbind(dictionary, additions[!additions$Bytestring %in% dictionary$Bytestring, ])
  dictionary[rev(order(nchar(dictionary$R.native, type = "chars"))), , drop = FALSE]
}
