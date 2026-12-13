#' Explore a parsed WhatsApp chat in Shiny
#'
#' @param data A data frame returned by \code{\link{parse_chat}}, including
#'   raw, anonymized and combined output.
#' @param view Choose the initial view. "auto" uses the anonymized columns
#'   when both views are available. With combined data the app can switch views.
#' @param launch If TRUE, run the app on localhost and open it in a browser.
#'   If FALSE, return the Shiny app object.
#' @details The app includes summary statistics, configurable WhatsR plots,
#'   interactive reply networks and a searchable, paginated record table.
#'   Filters apply across tabs. Reply plots use the selected records.
#'   Word clouds, keyword dispersion and maps require raw data. Anonymized
#'   views retain timestamps and aggregate features. The app runs locally by
#'   default. Map tiles in the raw location view are loaded from a map provider.
#'   Install the optional shiny package to use this function.
#' @return Invisibly returns the result of \code{shiny::runApp()} when the app
#'   stops, or a Shiny app object when \code{launch = FALSE}.
#' @export
explore_chat <- function(data, view = c("auto", "anonymous", "raw"), launch = TRUE) {
  view <- match.arg(view)
  checkmate::assert_flag(launch)
  required <- c("DateTime", "Sender", "TokCount", "Emoji", "Smilies", "URL", "Media", "Location")
  if (!is.data.frame(data) || !all(required %in% names(data)) ||
      !inherits(data$DateTime, "POSIXct")) {
    stop("'data' must be a data frame returned by parse_chat().", call. = FALSE)
  }
  has_raw <- "Message" %in% names(data)
  combined <- has_raw && all(paste0(c("Sender", "URL", "Media", "Location"), "_anon") %in% names(data))
  views <- if (combined) c("anonymous", "raw") else if (has_raw) "raw" else "anonymous"
  if (view == "auto") view <- views[1L]
  if (!view %in% views) stop("The requested view is unavailable in this parsed chat.", call. = FALSE)
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop('Install the optional shiny package with install.packages("shiny") to use explore_chat().', call. = FALSE)
  }

  valid_days <- as.Date(data$DateTime[!is.na(data$DateTime)], tz = "UTC")
  days <- if (length(valid_days)) range(valid_days) else rep(Sys.Date(), 2L)
  ui <- chat_explorer_ui(days, views, view)
  app <- shiny::shinyApp(ui, chat_explorer_server(data, view))
  if (!launch) return(app)
  invisible(shiny::runApp(app, host = "127.0.0.1", launch.browser = TRUE))
}

chat_explorer_view <- function(data, view) {
  system <- is_chat_system_message(data)
  columns <- c("DisplayOrder", "DateTime", "Sender", "TokCount", "Emoji", "EmojiDescriptions",
               "Smilies", "URL", "Media", "Location")
  if (view == "raw") columns <- c(columns, "Message", "SystemMessage", "Flat", "TokVec")
  if (view == "anonymous" && "Sender_anon" %in% names(data)) {
    for (field in c("Sender", "URL", "Media", "Location")) {
      data[[field]] <- data[[paste0(field, "_anon")]]
    }
  }
  if (view == "anonymous") {
    data$Sender <- as.character(data$Sender)
    data$Sender[system] <- "WhatsApp System Message"
    data$URL <- I(lapply(data$URL, anonymize_url_domains))
    data$Location <- ifelse(is.na(data$Location), NA_character_, "Location shared")
  }
  data[, intersect(columns, names(data)), drop = FALSE]
}

chat_explorer_plots <- function() {
  count_styles <- c("Frequency" = "bar", "Compare by sender" = "splitbar",
                    "Cumulative" = "cumsum", "Weekday \u00d7 hour" = "heatmap")
  list(
    "Messages" = list(fun = plot_messages, styles = c("Cumulative" = "cumsum",
      "By sender" = "bar", "Weekday \u00d7 hour" = "heatmap", "Share of messages" = "pie")),
    "Tokens over time" = list(fun = plot_tokens_over_time, styles = c("Cumulative" = "cumsum",
      "Per message" = "alltime", "By year" = "year", "By month of year" = "month",
      "By weekday" = "day", "By hour" = "hour", "Weekday \u00d7 hour" = "heatmap")),
    "Message length" = list(fun = plot_tokens, styles = c("Box plot" = "box",
      "Violin" = "violin", "Total by sender" = "bar", "Cumulative" = "cumsum")),
    "Emoji" = list(fun = plot_emoji, styles = count_styles, count = TRUE),
    "Smileys" = list(fun = plot_smilies, styles = count_styles, count = TRUE),
    "Links" = list(fun = plot_links, styles = count_styles, count = TRUE),
    "Media" = list(fun = plot_media, styles = count_styles, count = TRUE),
    "Reply times" = list(fun = plot_replytimes, styles = c("Box plot" = "box", "Heatmap" = "heatmap")),
    "Reply network" = list(fun = plot_network, widget = "network"),
    "Activity network" = list(fun = plot_activity_network, widget = "network"),
    "Word cloud" = list(fun = plot_wordcloud, raw = TRUE),
    "Keyword dispersion" = list(fun = plot_lexical_dispersion, raw = TRUE),
    "Locations" = list(fun = plot_locations, raw = TRUE, widget = "map")
  )
}

chat_explorer_ui <- function(days, views, view) {
  t <- shiny::tags
  folder <- system.file("shiny", package = "WhatsR", mustWork = TRUE)
  shiny::fluidPage(
    title = "WhatsR Chat explorer",
    t$head(t$style(shiny::HTML(paste(readLines(file.path(folder, "explore.css")), collapse = "\n"))),
           t$script(shiny::HTML(paste(readLines(file.path(folder, "explore.js")), collapse = "\n")))),
    t$header(class = "mast", t$div(class = "mast-inner",
      t$div(class = "wordmark", t$span(class = "chat-mark", "aria-hidden" = "true"),
            t$strong("WhatsR"), t$span(class = "mast-divider"), "Chat explorer"),
      if (length(views) > 1L) shiny::selectInput("view", "Data view",
        c("Anonymized" = "anonymous", "Raw" = "raw"), selected = view)
      else t$span(class = "single-view", if (view == "raw") "Raw view" else "Anonymized view"))),
    t$main(class = "chat-layout",
      shiny::tabsetPanel(id = "section",
        header = shiny::tagList(
          t$div(class = "page-heading", shiny::uiOutput("heading"), shiny::textOutput("scope")),
          t$details(class = "filters", id = "filters",
            t$summary(shiny::icon("sliders"), shiny::textOutput("filter_label", inline = TRUE)),
            t$div(class = "filter-fields",
              shiny::dateRangeInput("days", "Date range (UTC)", start = days[1L], end = days[2L],
                                    min = days[1L], max = days[2L], separator = "to"),
              shiny::selectizeInput("senders", "Senders", choices = NULL, multiple = TRUE,
                                    options = list(placeholder = "All senders")),
              shiny::checkboxInput("hide_system", "Hide WhatsApp System Messages"),
              shiny::actionButton("reset_filters", "Reset filters")))),
        shiny::tabPanel("Overview", value = "overview", icon = shiny::icon("table-columns"),
          t$div(class = "overview-grid",
            t$section(class = "activity-panel",
              t$div(class = "panel-head", t$h2("Activity by hour"),
                shiny::radioButtons("rhythm_unit", "Activity measure", c("Records", "Tokens"),
                                    inline = TRUE)),
              shiny::uiOutput("rhythm")),
            t$section(class = "people-panel",
              t$h2("Participant activity"), shiny::uiOutput("participants"))),
          t$section(class = "feature-section", t$h2("Message features"), shiny::uiOutput("stats"))),
        shiny::tabPanel("Visualizations", value = "plots", icon = shiny::icon("chart-line"),
          t$div(class = "plot-workbench",
            t$aside(class = "plot-tools", shiny::selectInput("chart", "Visualization", choices = NULL),
              shiny::uiOutput("plot_controls")),
            t$div(class = "plot-stage", shiny::uiOutput("plot_area"),
              t$button(type = "button", class = "expand-plot", hidden = NA,
                       shiny::icon("expand"), t$span("Expand chart"))))),
        shiny::tabPanel("Dataset", value = "dataset", icon = shiny::icon("table"),
          t$section(class = "data-panel",
            t$div(class = "table-tools",
              shiny::textInput("search", "Search records", placeholder = "Search displayed columns"),
              shiny::selectInput("columns", "Columns", c("Reading view", "All fields")),
              shiny::selectInput("table_order", "Sort", c("Oldest first", "Newest first", "Sender")),
              shiny::selectInput("page_size", "Rows per page", c(15, 30, 60), selected = 15)),
            t$div(class = "chat-scroll", tabindex = "0", role = "region", `aria-label` = "Chat records",
                  shiny::tableOutput("records")),
            t$div(class = "chat-pages", shiny::textOutput("page_info", inline = TRUE),
              shiny::actionButton("previous", "Previous"), shiny::actionButton("next_page", "Next")))))))
}

chat_explorer_server <- function(data, initial_view) {
  plots <- chat_explorer_plots()
  function(input, output, session) {
    view <- shiny::reactive(if (is.null(input$view)) initial_view else input$view)
    displayed <- shiny::reactive(chat_explorer_view(data, view()))

    shiny::observeEvent(view(), {
      choices <- sort(unique(as.character(displayed()$Sender)))
      shiny::updateSelectizeInput(session, "senders", choices = choices, selected = character(), server = TRUE)
      available <- names(plots)[!vapply(plots, function(x) isTRUE(x$raw) && view() != "raw", logical(1L))]
      families <- list("Conversation" = c("Messages", "Tokens over time", "Message length", "Reply times"),
                       "Message features" = c("Emoji", "Smileys", "Links", "Media", "Locations"),
                       "Networks" = c("Reply network", "Activity network"),
                       "Language" = c("Word cloud", "Keyword dispersion"))
      families <- lapply(families, intersect, y = available)
      shiny::updateSelectInput(session, "chart", choices = families[lengths(families) > 0L],
        selected = if (isTRUE(input$chart %in% available)) input$chart else "Messages")
    })
    shiny::observeEvent(input$reset_filters, {
      days <- as.Date(data$DateTime[!is.na(data$DateTime)], tz = "UTC")
      if (length(days)) shiny::updateDateRangeInput(session, "days", start = min(days), end = max(days))
      shiny::updateSelectizeInput(session, "senders", selected = character())
      shiny::updateCheckboxInput(session, "hide_system", value = FALSE)
    })

    selected <- shiny::reactive({
      d <- displayed()
      keep <- !is.na(d$DateTime)
      if (length(input$days) == 2L && !anyNA(input$days)) {
        day <- as.Date(d$DateTime, tz = "UTC")
        keep <- keep & !is.na(day) & day >= input$days[1L] & day <= input$days[2L]
      }
      senders <- intersect(input$senders, d$Sender)
      if (length(senders)) keep <- keep & d$Sender %in% senders
      if (isTRUE(input$hide_system)) keep <- keep & !is_chat_system_message(d)
      d <- d[keep, , drop = FALSE]
      d$Sender <- droplevels(factor(d$Sender))
      d$TimeOrder <- order(d$DateTime, seq_len(nrow(d)))
      d
    })

    output$scope <- shiny::renderText({
      d <- selected()
      period <- if (nrow(d)) paste(format(range(d$DateTime), "%d %b %Y", tz = "UTC"), collapse = " \u2013 ")
      paste(c(if (view() == "raw") "Raw view" else "Anonymized view",
              paste0(format(nrow(d), big.mark = ","), " of ", format(nrow(data), big.mark = ","), " records"),
              if (length(period)) paste(period, "UTC")), collapse = "  \u00b7  ")
    })
    output$heading <- shiny::renderUI({
      title <- switch(if (length(input$section)) input$section else "overview",
        plots = "Visualizations", dataset = "Conversation records", "Conversation overview")
      shiny::tags$h1(title)
    })
    output$filter_label <- shiny::renderText({
      dates <- as.Date(data$DateTime[!is.na(data$DateTime)], tz = "UTC")
      changed <- length(input$days) == 2L && length(dates) && !anyNA(input$days) &&
        any(input$days != range(dates))
      count <- sum(changed, length(input$senders) > 0L, isTRUE(input$hide_system))
      if (count) sprintf("Filters (%d active)", count) else "Filters"
    })
    shiny::observeEvent(input$focus_sender, {
      if (input$focus_sender %in% displayed()$Sender) {
        shiny::updateSelectizeInput(session, "senders", selected = input$focus_sender)
      }
    })
    shiny::observeEvent(input$open_plot, {
      spec <- plots[[input$open_plot]]
      shiny::req(!is.null(spec), !isTRUE(spec$raw) || view() == "raw")
      shiny::updateSelectInput(session, "chart", selected = input$open_plot)
      shiny::updateTabsetPanel(session, "section", selected = "plots")
    })
    summary_counts <- shiny::reactive(summarize_chat(selected()))
    output$rhythm <- shiny::renderUI({
      t <- shiny::tags
      d <- selected()
      shiny::validate(shiny::need(nrow(d) > 0L, "No records match these filters."))
      tokens <- identical(input$rhythm_unit, "Tokens")
      hour <- as.POSIXlt(d$DateTime, tz = "UTC")$hour
      values <- if (tokens) d$TokCount else rep(1L, nrow(d))
      counts <- as.numeric(tapply(values, factor(hour, levels = 0:23), sum, na.rm = TRUE))
      counts[is.na(counts)] <- 0
      unit <- if (tokens) "tokens" else "records"
      other <- if (tokens) paste(nrow(d), "records") else paste(sum(d$TokCount, na.rm = TRUE), "tokens")
      active_days <- length(unique(as.Date(d$DateTime, tz = "UTC")))
      peak <- max(counts)
      shiny::tagList(
        t$div(class = "rhythm-total", format(sum(counts), big.mark = ","), t$span(unit)),
        t$p(class = "rhythm-meta", sprintf("%s across %d active %s", other, active_days,
                                           if (active_days == 1L) "day" else "days")),
        t$div(class = "hour-bars", role = "group", `aria-label` = "Hourly activity in UTC",
          lapply(0:23, function(h) {
            value <- counts[h + 1L]
            label <- sprintf("%02d:00 UTC \u00b7 %s %s", h, value, unit)
            t$div(class = "hour", tabindex = if (h == 0L) "0" else "-1", `aria-label` = label, `data-tip` = label,
              t$span(class = if (value && value == peak) "bar peak" else "bar",
                style = sprintf("height:%.3f%%", 100 * value / max(peak, 1))))
          })),
        t$div(class = "hour-ticks", lapply(c("00:00", "06:00", "12:00", "18:00"), t$span)),
        t$div(class = "rhythm-footer", t$span("Hour of day (UTC)"),
          t$button(type = "button", class = "chart-link",
            `data-plot` = if (tokens) "Tokens over time" else "Messages",
            "Explore chart", shiny::icon("arrow-right"))))
    })
    output$stats <- shiny::renderUI({
      t <- shiny::tags
      fields <- c("Emoji", "Smilies", "Links", "Media", "Location", "SystemMessages")
      labels <- c("Emoji", "Smileys", "Links", "Media", "Locations", "WhatsApp System Messages")
      icons <- c("face-smile", "comment", "link", "image", "location-dot", "circle-info")
      values <- unlist(summary_counts()[paste0("NumberOf", fields)])
      t$div(class = "feature-grid", lapply(seq_along(fields), function(i) {
        target <- labels[i]
        clickable <- target %in% names(plots) && (!isTRUE(plots[[target]]$raw) || view() == "raw")
        content <- shiny::tagList(t$span(class = "feature-icon", shiny::icon(icons[i])),
          t$strong(format(values[i], big.mark = ",")), t$span(class = "feature-label", labels[i]))
        if (clickable) t$button(type = "button", class = "feature", `data-plot` = target,
          `aria-label` = paste("Explore", target, values[i]), content, shiny::icon("arrow-right"))
        else t$div(class = "feature", content)
      }))
    })
    output$participants <- shiny::renderUI({
      t <- shiny::tags
      d <- selected()
      d <- d[!is_chat_system_message(d) & !is.na(d$Sender), , drop = FALSE]
      shiny::validate(shiny::need(nrow(d) > 0L, "No participant activity for these filters."))
      groups <- split(d$TokCount, d$Sender, drop = TRUE)
      messages <- lengths(groups)
      ranked <- order(-messages, names(groups))
      shiny::tagList(t$p(class = "people-summary",
        sprintf("%d %s \u00b7 %s messages", length(groups), if (length(groups) == 1) "sender" else "senders",
                format(nrow(d), big.mark = ","))),
        t$div(class = "people-list", lapply(ranked, function(i) {
          sender <- names(groups)[i]
          share <- 100 * messages[i] / nrow(d)
          t$button(type = "button", class = "person", `data-sender` = sender,
            title = paste("Filter to", sender), `aria-label` = paste("Filter to", sender),
            t$span(class = "person-line", t$strong(sender), t$b(messages[i])),
            t$span(class = "track", t$span(style = sprintf("width:%.3f%%", share))),
            t$span(class = "person-line small", t$span(sprintf("%.0f%% of messages", share)),
                   t$span(paste(sum(groups[[i]], na.rm = TRUE), "tokens"))))
        })))
    })

    chat_explorer_plot_outputs(input, output, selected, view, plots)
    chat_explorer_table_outputs(input, output, selected)
  }
}

chat_explorer_plot_outputs <- function(input, output, selected, view, plots) {
  chart <- shiny::reactive({
    spec <- plots[[if (length(input$chart)) input$chart else "Messages"]]
    shiny::req(!isTRUE(spec$raw) || view() == "raw")
    spec
  })
  output$plot_controls <- shiny::renderUI({
    spec <- chart()
    shiny::tagList(
      if (length(spec$styles)) shiny::radioButtons("style", "Chart style", spec$styles, inline = TRUE),
      if (isTRUE(spec$count)) shiny::conditionalPanel("input.style === 'splitbar'",
        shiny::sliderInput("top", "Top categories", 1, 50, 20)),
      if (identical(input$chart, "Reply times")) shiny::selectInput("reply_type", "Measure",
        c("Reply time" = "replytime", "Reaction time" = "reactiontime")),
      if (identical(spec$widget, "network") || identical(input$chart, "Reply times"))
        shiny::checkboxInput("collapse", "Combine consecutive messages by sender"),
      if (identical(spec$widget, "network")) {
        features <- c("Tokens" = "TokCount", "Emoji" = "EmojiCount", "Smileys" = "SmilieCount",
                      "Links" = "URLCount", "Media" = "MediaCount", "Locations" = "LocationCount")
        if (identical(input$chart, "Activity network"))
          shiny::tagList(shiny::selectInput("step", "Playback step", c("Day" = "day", "Message" = "message")),
            shiny::selectizeInput("edges", "Edge features", features, selected = "TokCount", multiple = TRUE))
        else shiny::selectInput("edge", "Edge width", c("Replies" = "n", features))
      },
      if (identical(input$chart, "Word cloud")) shiny::tagList(
        shiny::checkboxInput("word_split", "Compare by sender"),
        shiny::numericInput("word_min", "Minimum word frequency", 2, min = 1, step = 1),
        shiny::selectInput("stop_words", "Remove common words", c("Off", "English", "German"))),
      if (identical(input$chart, "Keyword dispersion")) shiny::tagList(
        shiny::textInput("keywords", "Keywords (comma-separated)"),
        shiny::selectInput("keyword_axis", "Horizontal axis", c("Time" = "time", "Position" = "position"))),
      if (identical(input$chart, "Links") && view() == "raw")
        shiny::checkboxInput("domains", "Group links by domain", value = TRUE),
      if (identical(input$chart, "Locations")) shiny::sliderInput("zoom", "Map zoom", 1, 18, 5)
    )
  })
  output$plot_area <- shiny::renderUI({
    widget <- chart()$widget
    if (identical(widget, "network")) visNetwork::visNetworkOutput("network", height = "585px")
    else if (identical(widget, "map")) leaflet::leafletOutput("map", height = "585px")
    else shiny::imageOutput("plot_image", height = "auto")
  })

  visual <- shiny::reactive({
    spec <- chart()
    d <- selected()
    shiny::validate(shiny::need(nrow(d) > 0L, "No records match these filters."))
    period <- range(d$DateTime, na.rm = TRUE) + c(-1, 1)
    args <- list(data = d, starttime = format(period[1L], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                 endtime = format(period[2L], "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    if (length(spec$styles)) {
      args$plot <- if (isTRUE(input$style %in% spec$styles)) input$style else unname(spec$styles[1L])
    }
    if (isTRUE(spec$count) && identical(args$plot, "splitbar")) {
      args$top <- if (is.null(input$top)) 20L else as.integer(input$top)
    }
    if (identical(input$chart, "Media")) {
      shiny::validate(shiny::need(any(!is.na(media_plot_extensions(unlist(d$Media)))),
        "No file types are available. Exports without media can record omitted attachments in the dataset."))
    }
    fields <- switch(if (length(input$chart)) input$chart else "Messages",
      "Reply times" = list(type = if (is.null(input$reply_type)) "replytime" else input$reply_type,
                           aggregate_sessions = isTRUE(input$collapse)),
      "Reply network" = list(edgetype = if (is.null(input$edge)) "n" else input$edge,
                             collapse_sessions = isTRUE(input$collapse)),
      "Activity network" = {
        shiny::validate(shiny::need(length(input$edges) > 0L, "Choose at least one edge feature."))
        list(edgetype = input$edges, step = if (is.null(input$step)) "day" else input$step,
             collapse_sessions = isTRUE(input$collapse))
      },
      "Word cloud" = {
        stop <- if (is.null(input$stop_words)) "off" else tolower(input$stop_words)
        shiny::validate(shiny::need(isTRUE(input$word_min >= 1), "Enter a minimum frequency of at least one."))
        list(comparison = isTRUE(input$word_split), remove_stops = stop != "off",
             stop = if (stop == "off") "english" else stop, min_occur = input$word_min)
      },
      "Keyword dispersion" = {
        keywords <- trimws(strsplit(if (is.null(input$keywords)) "" else input$keywords, ",", fixed = TRUE)[[1L]])
        keywords <- unique(keywords[nzchar(keywords)])
        shiny::validate(shiny::need(length(keywords) > 0L, "Enter at least one keyword."))
        list(keywords = keywords, x_axis = if (is.null(input$keyword_axis)) "time" else input$keyword_axis)
      },
      "Links" = list(use_domains = view() != "raw" || !identical(input$domains, FALSE)),
      "Locations" = list(mapzoom = if (is.null(input$zoom)) 5 else input$zoom))
    result <- tryCatch(do.call(spec$fun, c(args, fields)), error = identity)
    if (inherits(result, "error")) shiny::validate(conditionMessage(result))
    shiny::validate(shiny::need(!is.null(result), "No data for this visualization in the current selection."))
    result
  })

  output$plot_image <- shiny::renderImage({
    shiny::req(is.null(chart()$widget))
    path <- tempfile(fileext = ".png")
    width <- shiny::getDefaultReactiveDomain()$clientData$output_plot_image_width
    if (is.null(width) || !is.finite(width) || width < 100) width <- 850
    width <- min(width, 1800)
    ragg::agg_png(path, width = width, height = 565, res = 96, scaling = 1)
    device <- grDevices::dev.cur()
    completed <- FALSE
    on.exit({
      grDevices::dev.off(device)
      if (!completed) unlink(path)
    }, add = TRUE)
    print(visual())
    completed <- TRUE
    list(src = path, contentType = "image/png", width = width, alt = input$chart)
  }, deleteFile = TRUE)
  output$network <- visNetwork::renderVisNetwork({
    shiny::req(identical(chart()$widget, "network"))
    visual()
  })
  output$map <- leaflet::renderLeaflet({
    shiny::req(identical(chart()$widget, "map"))
    visual()
  })
}

chat_explorer_table_outputs <- function(input, output, selected) {
  # Only formatted display fields participate in search and sorting.
  display_fields <- shiny::reactive({
    d <- selected()
    columns <- c("DisplayOrder", "DateTime", "Sender", "Message", "SystemMessage",
                 "TokCount", "Emoji", "Smilies", "URL", "Media", "Location")
    shown <- d[, intersect(columns, names(d)), drop = FALSE]
    shown$DateTime <- format(shown$DateTime, "%Y-%m-%d %H:%M:%S", tz = "UTC")
    if (!identical(input$columns, "All fields")) {
      if ("Message" %in% names(shown)) {
        sys <- !is.na(shown$SystemMessage)
        shown$Message[sys] <- shown$SystemMessage[sys]
        shown <- shown[, intersect(c("DisplayOrder", "DateTime", "Sender", "Message", "TokCount"), names(shown)), drop = FALSE]
      } else {
        shown <- shown[, intersect(c("DisplayOrder", "DateTime", "Sender", "TokCount", "Emoji", "Media"), names(shown)), drop = FALSE]
      }
    }
    for (field in names(shown)[vapply(shown, is.list, logical(1L))]) {
      shown[[field]] <- vapply(shown[[field]], function(values) {
        values <- unlist(values, use.names = FALSE)
        paste(values[!is.na(values)], collapse = " \u00b7 ")
      }, character(1L))
    }
    shown
  })
  records <- shiny::reactive({
    shown <- display_fields()
    query <- if (is.null(input$search)) "" else trimws(input$search)
    if (nzchar(query)) {
      matches <- lapply(shown, function(x) stringi::stri_detect_fixed(as.character(x),
        query, case_insensitive = TRUE))
      keep <- Reduce("|", lapply(matches, function(x) !is.na(x) & x))
      shown <- shown[keep, , drop = FALSE]
    }
    sort_by <- if (identical(input$table_order, "Sender")) order(shown$Sender, shown$DateTime) else
      order(shown$DateTime, decreasing = identical(input$table_order, "Newest first"))
    shown <- shown[sort_by, , drop = FALSE]
    labels <- c(DisplayOrder = "Record", DateTime = "Time (UTC)", SystemMessage = "System message",
                TokCount = "Tokens", Smilies = "Smileys")
    relabel <- intersect(names(labels), names(shown))
    names(shown)[match(relabel, names(shown))] <- labels[relabel]
    shown
  })
  page <- shiny::reactiveVal(1L)
  size <- shiny::reactive(if (is.null(input$page_size)) 15L else as.integer(input$page_size))
  pages <- shiny::reactive(max(1L, ceiling(nrow(records()) / size())))
  shiny::observeEvent(list(records(), size()), page(1L))
  shiny::observeEvent(input$previous, page(max(1L, page() - 1L)))
  shiny::observeEvent(input$next_page, page(min(pages(), page() + 1L)))
  session <- shiny::getDefaultReactiveDomain()
  shiny::observe({
    session$sendCustomMessage("whatsr-page-buttons", list(first = page() <= 1L, last = page() >= pages()))
  })
  output$page_info <- shiny::renderText(paste0("Page ", page(), " of ", pages(),
                                              " \u00b7 ", nrow(records()), " records"))
  output$records <- shiny::renderTable({
    result <- records()
    shiny::validate(shiny::need(nrow(result) > 0L, "No records match this search and selection."))
    first <- (page() - 1L) * size() + 1L
    first <- min(first, nrow(result))
    result[seq.int(first, min(nrow(result), first + size() - 1L)), , drop = FALSE]
  }, striped = TRUE, spacing = "s", digits = 0, na = "")
}
