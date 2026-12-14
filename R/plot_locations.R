#' @title Plotting locations sent in 'WhatsApp' chat logs on maps
#' @description Plots shared coordinates from the unanonymized 'Location' column on the original detailed Leaflet tile map. Distinct points are fitted into view; the tile basemap requires the optional leaflet package and an internet connection.
#' @param data A 'WhatsApp' chatlog that was parsed with \code{\link[WhatsR]{parse_chat}}with anonymize= FALSE or anonymize = "add".
#' @param names A vector of author names that the plots will be restricted to.
#' @param starttime Datetime that is used as the minimum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param endtime Datetime that is used as the maximum boundary for exclusion. Is parsed with \code{\link[base]{as.POSIXct}}. Standard format is "yyyy-mm-dd hh:mm". Is interpreted as UTC to be compatible with 'WhatsApp' timestamps.
#' @param mapzoom Zoom level for a single location or coincident points. Distinct locations are fitted automatically. Default is 5.
#' @param return_data If TRUE, returns a data frame of LatLon coordinates extracted from the chat for more elaborate plotting. Default is FALSE.
#' @param jitter_value Amount of random jitter to add to coordinates. Default NA leaves exact locations unchanged.
#' @param jitter_seed Seed for adding random jitter to coordinates. Passed to \code{\link[base]{set.seed}}
#' @param exclude_sm If TRUE, excludes WhatsApp System Messages, including when names are selected explicitly. Default is FALSE.
#' @import ggplot2
#' @importFrom dplyr %>%
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom stats runif
#' @importFrom stringi stri_match_all_regex
#' @importFrom methods is
#' @export
#' @return Plots for geolocation and/or a data frame of latitude and longitude coordinates
#' @examples
#' data <- readRDS(system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR"))
#' if (requireNamespace("leaflet", quietly = TRUE)) plot_locations(data)
#'
### Plotting locations conained in WhatsApp chat logs on maps
plot_locations <- function(data,
                           names = "all",
                           starttime = "1960-01-01 00:00",
                           endtime = "2200-01-01 00:00",
                           mapzoom = 5,
                           return_data = FALSE,
                           jitter_value = NA,
                           jitter_seed = 12345,
                           exclude_sm = FALSE
                           ) {

   # First of all, we assign local variable with NULL to prevent package build error: https://www.r-bloggers.com/no-visible-binding-for-global-variable/
   cond <- Lon <- Lat <- Sender <- NULL

   if (!is.data.frame(data) || !all(c("DateTime", "Sender", "Location") %in% colnames(data))) {
     stop("data must be a parsed chat with DateTime, Sender, and Location columns.", call. = FALSE)
   }
   if (nrow(data) == 0) stop("No messages available for location plotting.", call. = FALSE)
   if (!inherits(data$DateTime, "POSIXct") || anyNA(data$DateTime)) {
     stop("DateTime must contain valid POSIXct timestamps.", call. = FALSE)
   }
   if (!is.numeric(mapzoom) || length(mapzoom) != 1 || is.na(mapzoom) ||
       !is.finite(mapzoom) || mapzoom < 0 || mapzoom > 18) {
     stop("mapzoom must be a single number between 0 and 18.", call. = FALSE)
   }
   if (length(jitter_value) != 1 || !(is.numeric(jitter_value) || is.na(jitter_value)) ||
       (!is.na(jitter_value) && (!is.finite(jitter_value) || jitter_value < 0))) {
     stop("jitter_value must be NA or a nonnegative number.", call. = FALSE)
   }
   if (!is.numeric(jitter_seed) || length(jitter_seed) != 1 ||
       is.na(jitter_seed) || !is.finite(jitter_seed)) {
     stop("jitter_seed must be a single finite number.", call. = FALSE)
   }
   if (!is.logical(return_data) || length(return_data) != 1 || is.na(return_data)) {
     stop("return_data must be TRUE or FALSE.", call. = FALSE)
   }
   if (!is.logical(exclude_sm) || length(exclude_sm) != 1 || is.na(exclude_sm)) {
     stop("exclude_sm must be TRUE or FALSE.", call. = FALSE)
   }
   if (length(names) == 0 || anyNA(names)) stop("names must contain sender names or 'all'.", call. = FALSE)

   parse_bound <- function(value, label) {
     if (!is.character(value) || length(value) != 1 || is.na(value)) {
       stop(paste0(label, " must be one UTC date-time string."), call. = FALSE)
     }
     parsed <- tryCatch(as.POSIXct(value, tz = "UTC"), error = function(e) as.POSIXct(NA, tz = "UTC"))
     if (is.na(parsed)) stop(paste0(label, " must be a valid UTC date-time string."), call. = FALSE)
     parsed
   }
   start_boundary <- parse_bound(starttime, "starttime")
   end_boundary <- parse_bound(endtime, "endtime")
   if (start_boundary >= end_boundary) stop("starttime must be before endtime.", call. = FALSE)
   sender_levels <- sort(unique(as.character(data$Sender)))
   sender_palette <- stats::setNames(grDevices::hcl.colors(length(sender_levels), "Dark 3"), sender_levels)

   # setting starttime
   if (start_boundary <= min(data$DateTime)) {
     starttime <- min(data$DateTime)
   } else {
     starttime <- start_boundary
   }

   # setting endtime
   if (end_boundary >= max(data$DateTime)) {
     endtime <- max(data$DateTime)
   } else {
     endtime <- end_boundary
   }

   # setting names argument
   if (length(names) == 1 && names == "all") {
     if (exclude_sm == TRUE) {
       # All names in the dataframe except System Messages
       names <- unique(data$Sender)[unique(data$Sender) != "WhatsApp System Message"]

       # dropping empty levels
       if (is.factor(names)) {
         names <- droplevels(names)
       }
     } else {
       # including system messages
       names <- unique(data$Sender)
     }
   }

   # Keep sender/time selection independent of extracted link order.
   data <- data[is.element(data$Sender, names) & data$DateTime >= starttime & data$DateTime <= endtime, , drop = FALSE]
   if (exclude_sm) data <- data[data$Sender != "WhatsApp System Message", , drop = FALSE]
   if (nrow(data) == 0) stop("No messages available for location plotting after filtering.", call. = FALSE)

   # Each matched coordinate pair keeps the row index of its originating message.
   location_text <- if (is.list(data$Location)) {
     vapply(data$Location, function(x) paste(unlist(x), collapse = " "), character(1))
   } else {
     as.character(data$Location)
   }
   coordinate_pattern <- paste0(
     "https://maps\\.google\\.com/[^\\s<>]*?[?&]q=",
     "([+-]?(?:\\d+(?:\\.\\d+)?|\\.\\d+)),",
     "([+-]?(?:\\d+(?:\\.\\d+)?|\\.\\d+))(?=[&#\\s<>]|$)"
   )
   matches <- lapply(stri_match_all_regex(location_text, coordinate_pattern), function(m) {
     m[!is.na(m[, 1]), , drop = FALSE]
   })
   counts <- vapply(matches, nrow, integer(1))
   if (sum(counts) == 0) stop("No valid Google Maps coordinates in the selected messages.", call. = FALSE)
   source_rows <- rep(seq_along(matches), counts)
   matched <- do.call(rbind, matches)
   coordinates <- data.frame(Lat = as.numeric(matched[, 2]), Lon = as.numeric(matched[, 3]))
   valid <- is.finite(coordinates$Lat) & coordinates$Lat >= -90 & coordinates$Lat <= 90 &
     is.finite(coordinates$Lon) & coordinates$Lon >= -180 & coordinates$Lon <= 180
   skipped_links <- grepl("https://maps.google.com", location_text, fixed = TRUE) &
     !(seq_along(location_text) %in% source_rows[valid])
   source_rows <- source_rows[valid]
   coordinates <- coordinates[valid, , drop = FALSE]
   if (nrow(coordinates) == 0) stop("No valid Google Maps coordinates in the selected messages.", call. = FALSE)
   if (any(!valid) || any(skipped_links)) warning("Ignored invalid Google Maps coordinates.", call. = FALSE)

   # Preserve the same jitter sequence as before, without changing caller RNG state.
   if (!is.na(jitter_value)) {
     had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
     if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
     on.exit({
       if (had_seed) {
         assign(".Random.seed", old_seed, envir = .GlobalEnv)
       } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
         rm(".Random.seed", envir = .GlobalEnv)
       }
     }, add = TRUE)
     set.seed(jitter_seed)
     coordinates <- coordinates + runif(nrow(coordinates) * 2, -jitter_value, jitter_value)
   }

   LatLong <- cbind.data.frame(data[source_rows, c("DateTime", "Sender"), drop = FALSE], coordinates)

   # Each sender keeps the same colour when the chat is filtered.
   unique_senders <- unique(LatLong$Sender)
   colors <- unname(sender_palette[as.character(unique_senders)])
   LatLong$color <- colors[match(LatLong$Sender, unique_senders)]

   # Keep the original Leaflet raster-tile backbone and its detailed map.
   if (return_data) return(LatLong)
   if (!requireNamespace("leaflet", quietly = TRUE)) {
     stop('Install the optional leaflet package to render location maps.', call. = FALSE)
   }

   map <- leaflet::leaflet(LatLong) %>% leaflet::addTiles(
     urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
     attribution = "&copy; <a href='https://www.openstreetmap.org/copyright'>OpenStreetMap contributors</a>")
   if (nrow(LatLong) > 1 &&
       (diff(range(LatLong$Lon)) > 0 || diff(range(LatLong$Lat)) > 0)) {
     map <- leaflet::fitBounds(map, min(LatLong$Lon), min(LatLong$Lat),
                      max(LatLong$Lon), max(LatLong$Lat))
   } else {
     map <- leaflet::setView(map, LatLong$Lon[1], LatLong$Lat[1], zoom = mapzoom)
   }
   time_label <- paste0(format(starttime, "%Y-%m-%d %H:%M", tz = "UTC"), " to ",
                        format(endtime, "%Y-%m-%d %H:%M", tz = "UTC"), " UTC")
   map <- map %>% leaflet::addControl(
     html = paste0("<strong>Shared locations</strong><br><small>", time_label, "</small>"),
     position = "topleft") %>% leaflet::addCircleMarkers(~Lon, ~Lat,
       color = ~color, fillColor = ~color, popup = format(LatLong$DateTime, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
       radius = 7, weight = 1, opacity = 0.85, fillOpacity = 0.8) %>%
     leaflet::addLegend("bottomleft", colors = colors, labels = htmltools::htmlEscape(as.character(unique_senders)),
               title = "Sender")

   map
}
