#' Explore a parsed WhatsApp chat in Shiny
#'
#' @param data A data frame returned by \code{\link{parse_chat}}, including
#'   raw, anonymized and combined output.
#' @param view Choose the initial view. "auto" uses the anonymized columns
#'   when both views are available. With combined data the app can switch views.
#' @param launch If TRUE, run the app on localhost and open it in a browser.
#'   If FALSE, return the Shiny app object.
#' @details The app includes summary statistics, configurable WhatsR plots,
#'   an adaptive activity history, chart previews, and a searchable message table.
#'   Date, sender, and WhatsApp System Messages filters apply across tabs. Each chart
#'   has display controls for the shared selection. Plots and statistics treat
#'   excluded senders as if they had never participated. This can change reply
#'   times and who appears to have replied to whom.
#'   Word clouds, keyword dispersion and maps require raw data. Anonymized
#'   views retain timestamps and aggregate features. The app runs locally by
#'   default. The raw location view uses the optional leaflet package and loads map
#'   tiles from a map provider.
#'   Install the optional shiny package to use this function.
#' @return Invisibly returns the result of \code{shiny::runApp()} when the app
#'   stops, or a Shiny app object when \code{launch = FALSE}.
#' @export
explore_chat <- function(data, view = c("auto", "anonymous", "raw"), launch = TRUE) {
  view <- match.arg(view)
  checkmate::assert_flag(launch)
  required <- c("DateTime", "Sender", "TokCount", "Emoji", "Smilies", "URL", "Media", "Location")
  require_chat_columns(data, required)
  if (!inherits(data$DateTime, "POSIXct")) stop("DateTime must contain POSIXct timestamps.", call. = FALSE)
  views <- chat_explorer_views(data)
  if (view == "auto" && identical(views, "raw") &&
      (!"Message" %in% names(data) || "Sender_anon" %in% names(data))) {
    stop('Anonymous view unavailable. Use view = "raw" to display the original columns.', call. = FALSE)
  }
  if (view == "auto") view <- views[1L]
  if (!view %in% views) stop("The requested view is unavailable in this parsed chat.", call. = FALSE)
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop('Install the optional shiny package with install.packages("shiny") to use explore_chat().', call. = FALSE)
  }

  days <- chat_explorer_days(data)
  ui <- chat_explorer_ui(days, views, view, chat_time_zone(data))
  app <- shiny::shinyApp(ui, chat_explorer_server(data, view))
  if (!launch) return(app)
  invisible(shiny::runApp(app, host = "127.0.0.1", launch.browser = TRUE))
}

chat_explorer_views <- function(data) {
  anonymous <- anonymous_chat_columns(data)
  if (is.null(anonymous) || any(vapply(anonymous[c("URL", "Media", "Location")], is.null, logical(1)))) {
    return("raw")
  }
  if ("Sender_anon" %in% names(data)) c("anonymous", "raw") else "anonymous"
}

chat_explorer_days <- function(data) {
  valid_days <- as.Date(data$DateTime[!is.na(data$DateTime)], tz = chat_time_zone(data))
  if (length(valid_days)) range(valid_days) else rep(Sys.Date(), 2L)
}

chat_explorer_number <- function(value) {
  format(value, big.mark = ",", scientific = FALSE, trim = TRUE)
}

chat_explorer_view <- function(data, view) {
  columns <- c("DisplayOrder", "DateTime", "Sender", "TokCount", "Emoji", "EmojiDescriptions",
               "Smilies", "URL", "Media", "Location", "Mentions")
  if (view == "raw") {
    columns <- c(columns, "Sender_anon", "Message", "SystemMessage", "Flat", "TokVec")
  } else {
    system <- is_chat_system_message(data)
    anonymous <- anonymous_chat_columns(data)
    if (is.null(anonymous)) {
      stop("The anonymous view is unavailable in this parsed chat.", call. = FALSE)
    }
    for (field in names(anonymous)) data[[field]] <- anonymous[[field]]
    data$Sender <- as.character(data$Sender)
    data$Sender[system] <- "WhatsApp System Message"
    data$URL <- I(lapply(data$URL, anonymize_url_domains))
    data$Location <- ifelse(is.na(data$Location), NA_character_, "Location shared")
  }
  data[, intersect(columns, names(data)), drop = FALSE]
}

chat_explorer_ui <- function(days, views, view, tz) {
  t <- shiny::tags
  folder <- system.file("shiny", package = "WhatsR", mustWork = TRUE)
  logo <- file.path(folder, "WhatsR_sticker.png")
  logo_src <- paste0("data:image/png;base64,",
                     jsonlite::base64_enc(readBin(logo, "raw", n = file.info(logo)$size)))
  shiny::fluidPage(
    title = "WhatsR Chat Explorer",
    t$head(t$style(shiny::HTML(paste(readLines(file.path(folder, "explore.css")), collapse = "\n"))),
           t$script(shiny::HTML(paste(readLines(file.path(folder, "explore.js")), collapse = "\n")))),
    t$header(class = "mast", t$div(class = "mast-inner",
      t$div(class = "wordmark",
        t$img(src = logo_src, alt = "WhatsR logo", width = 43, height = 50),
        t$div(t$strong("WhatsR"), t$span("Chat Explorer"))),
      if (length(views) > 1L) shiny::radioButtons("view", "Data view",
        c("Anonymized" = "anonymous", "Raw" = "raw"), selected = view, inline = TRUE)
      else t$span(class = "single-view", if (view == "raw") "Raw view" else "Anonymized view"))),
    t$main(class = "chat-layout", id = "workspace",
      shiny::tabsetPanel(id = "section",
        header = shiny::tagList(
          t$div(class = "page-heading",
            shiny::conditionalPanel("input.section !== 'plots' && input.section !== 'dataset'",
                                    t$h1("Conversation overview")),
            shiny::conditionalPanel("input.section === 'plots'", t$h1("Visualizations")),
            shiny::conditionalPanel("input.section === 'dataset'", t$h1("Messages")),
            shiny::textOutput("scope")),
          t$section(class = "filters", id = "filters", `aria-labelledby` = "filters-title",
            t$div(class = "filters-head", t$h2(id = "filters-title", shiny::icon("sliders"), "Filters"),
              shiny::textOutput("filter_label", inline = TRUE),
              shiny::actionButton("reset_filters", "Reset filters")),
            t$div(class = "filter-fields",
              shiny::dateRangeInput("days", paste0("Date range (", tz, ")"), start = days[1L], end = days[2L],
                                    min = days[1L], max = days[2L], separator = "to"),
              shiny::selectizeInput("senders", "Senders", choices = NULL, multiple = TRUE,
                options = list(placeholder = "All senders")),
              shiny::checkboxInput("hide_system", "Hide WhatsApp System Messages")))),
        shiny::tabPanel("Explore", value = "overview", icon = shiny::icon("table-columns"),
          t$div(class = "overview-grid",
            t$section(class = "activity-panel",
              t$div(class = "panel-head", t$h2("Chat history"),
                shiny::radioButtons("history_measure", "Activity measure", c("Messages", "Tokens"),
                                    inline = TRUE)),
              shiny::uiOutput("history")),
            t$section(class = "people-panel",
              t$h2("Participant activity"), shiny::uiOutput("participants"))),
          t$section(class = "catalog", t$h2("Charts"), shiny::uiOutput("previews"))),
        shiny::tabPanel("Visualizations", value = "plots", icon = shiny::icon("chart-line"),
          t$div(class = "plot-workbench",
            t$aside(class = "plot-tools", shiny::selectInput("chart", "Chart", choices = NULL),
              shiny::uiOutput("plot_controls")),
            t$div(class = "plot-stage",
              t$div(class = "plot-toolbar", shiny::uiOutput("chart_heading"),
                t$button(type = "button", class = "expand-plot", hidden = NA,
                         shiny::icon("expand"), t$span("Expand chart"))),
              shiny::uiOutput("plot_area")))),
        shiny::tabPanel("Data", value = "dataset", icon = shiny::icon("table"),
          t$section(class = "data-panel",
            t$div(class = "table-tools",
              shiny::textInput("search", "Search messages", placeholder = "Search displayed columns"),
              shiny::selectInput("columns", "Columns", c("Reading view", "All fields")),
              shiny::selectInput("table_order", "Sort", c("Oldest first", "Newest first", "Sender")),
              shiny::selectInput("page_size", "Messages per page", c(15, 30, 60), selected = 15)),
            t$div(class = "chat-scroll", tabindex = "0", role = "region", `aria-label` = "Messages",
                  shiny::tableOutput("records")),
            t$div(class = "chat-pages", shiny::textOutput("page_info", inline = TRUE),
              shiny::actionButton("previous", "Previous"), shiny::actionButton("next_page", "Next")))))))
}

chat_explorer_server <- function(data, initial_view) {
  tz <- chat_time_zone(data)
  data <- chat_display_times(data, tz)
  plots <- chat_explorer_plots()
  views <- chat_explorer_views(data)
  days <- chat_explorer_days(data)
  function(input, output, session) {
    view <- shiny::reactive(if (is.null(input$view)) initial_view else input$view)
    displayed <- shiny::reactive(chat_explorer_view(data, view()))
    current_days <- shiny::reactive({
      if (length(input$days) == 2L && !anyNA(input$days)) sort(as.Date(input$days)) else days
    })
    senders <- shiny::reactiveVal(character())
    active <- shiny::reactiveVal(list(name = "Messages", revision = 0L, preset = list()))
    previous_view <- shiny::reactiveVal(initial_view)

    change_chart <- function(name, preset = list()) {
      revision <- shiny::isolate(active()$revision) + 1L
      active(list(name = name, revision = revision, preset = preset))
    }
    set_senders <- function(values) {
      values <- intersect(values, displayed()$Sender)
      senders(values)
      shiny::updateSelectizeInput(session, "senders", selected = values)
    }

    shiny::observeEvent(view(), {
      values <- senders()
      if (previous_view() != view() && length(values) && length(views) == 2L) {
        aliases <- as.character(data$Sender_anon)
        aliases[is_chat_system_message(data)] <- "WhatsApp System Message"
        values <- if (view() == "raw") data$Sender[aliases %in% values] else aliases[data$Sender %in% values]
      }
      choices <- sort(unique(as.character(displayed()$Sender)))
      values <- intersect(values, choices)
      senders(values)
      previous_view(view())
      shiny::updateSelectizeInput(session, "senders", choices = choices, selected = values, server = TRUE)
      menu <- chat_explorer_chart_choices(plots, view())
      name <- active()$name
      if (!name %in% unlist(menu, use.names = FALSE)) {
        name <- "Messages"
        change_chart(name)
      }
      shiny::updateSelectInput(session, "chart", choices = menu, selected = name)
    }, priority = 10L)
    shiny::observeEvent(input$senders, {
      senders(intersect(input$senders, displayed()$Sender))
    }, ignoreNULL = FALSE)
    shiny::observeEvent(input$reset_filters, {
      shiny::updateDateRangeInput(session, "days", start = days[1L], end = days[2L])
      shiny::updateCheckboxInput(session, "hide_system", value = FALSE)
      set_senders(character())
    })
    shiny::observeEvent(input$focus_sender, {
      if (input$focus_sender %in% displayed()$Sender) set_senders(input$focus_sender)
    })
    shiny::observeEvent(input$chart, {
      spec <- plots[[input$chart]]
      if (!is.null(spec) && (!isTRUE(spec$raw) || view() == "raw") && input$chart != active()$name) {
        change_chart(input$chart)
      }
    })

    selected <- shiny::reactive({
      d <- displayed()
      period <- current_days()
      dates <- as.Date(d$DateTime, tz = tz)
      keep <- !is.na(dates) & dates >= period[1L] & dates <= period[2L]
      if (length(senders())) keep <- keep & d$Sender %in% senders()
      if (isTRUE(input$hide_system)) keep <- keep & !is_chat_system_message(d)
      d <- d[keep, , drop = FALSE]
      d$Sender <- droplevels(factor(d$Sender))
      d$TimeOrder <- order(d$DateTime, seq_len(nrow(d)))
      d
    })

    preview_words <- shiny::reactive({
      if (view() == "raw") chat_explorer_preview_words(selected()) else NULL
    })
    shiny::observeEvent(input$open_plot, {
      request <- input$open_plot
      name <- request$chart
      shiny::req(is.character(name), length(name) == 1L, name %in% names(plots))
      spec <- plots[[name]]
      target_view <- view()
      if (isTRUE(spec$raw) && target_view != "raw") {
        shiny::req("raw" %in% views, isTRUE(request$raw))
        target_view <- "raw"
        shiny::updateRadioButtons(session, "view", selected = "raw")
      }
      preset <- spec$preview
      if (isTRUE(request$history) && name %in% c("Messages", "Tokens over time")) {
        preset$plot <- "cumsum"
      }
      if (name == "Network" && isTRUE(request$network_mode %in% c("reply", "mention", "timeline"))) {
        preset$network_mode <- request$network_mode
      }
      if (name == "Keyword dispersion" && view() == "raw") {
        preset$keywords <- paste(utils::head(names(preview_words()$counts), 2L), collapse = ", ")
      }
      change_chart(name, preset)
      shiny::updateSelectInput(session, "chart", choices = chat_explorer_chart_choices(plots, target_view),
                               selected = name)
      shiny::updateTabsetPanel(session, "section", selected = "plots")
      session$sendCustomMessage("whatsr-focus-chart", "plots")
    })

    output$scope <- shiny::renderText({
      period <- paste(format(current_days(), "%d %b %Y"), collapse = " \u2013 ")
      paste0(chat_explorer_number(nrow(selected())), " of ", chat_explorer_number(nrow(data)),
             " messages \u00b7 ", period, " ", tz)
    })
    output$filter_label <- shiny::renderText({
      count <- sum(any(current_days() != days), length(senders()) > 0L, isTRUE(input$hide_system))
      if (count) sprintf("%d active", count) else ""
    })
    output$history <- shiny::renderUI({
      measure <- if (identical(input$history_measure, "Tokens")) "Tokens" else "Messages"
      chart <- if (measure == "Tokens") "Tokens over time" else "Messages"
      shiny::tagList(chat_explorer_history(selected(), current_days(), measure),
                     chat_explorer_chart_link(chart, history = TRUE))
    })
    output$participants <- shiny::renderUI(chat_explorer_participants(selected()))
    output$previews <- shiny::renderUI({
      chat_explorer_previews(selected(), current_days(), view(), views, plots, preview_words())
    })

    chat_explorer_plot_outputs(input, output, session, selected, displayed, view, active, plots)
    chat_explorer_table_outputs(input, output, selected, tz)
  }
}

chat_explorer_table_outputs <- function(input, output, selected, tz) {
  # Only formatted display fields participate in search and sorting.
  display_fields <- shiny::reactive({
    d <- selected()
    columns <- c("DisplayOrder", "DateTime", "Sender", "Message", "SystemMessage",
                 "TokCount", "Emoji", "Smilies", "URL", "Media", "Location", "Mentions")
    shown <- d[, intersect(columns, names(d)), drop = FALSE]
    shown$DateTime <- format(shown$DateTime, "%Y-%m-%d %H:%M:%S", tz = tz)
    if (!identical(input$columns, "All fields")) {
      if ("Message" %in% names(shown)) {
        if ("SystemMessage" %in% names(shown)) {
          sys <- !is.na(shown$SystemMessage)
          shown$Message[sys] <- shown$SystemMessage[sys]
        }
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
    labels <- c(DisplayOrder = "Message #", DateTime = paste0("Time (", tz, ")"), SystemMessage = "WhatsApp System Message",
                TokCount = "Tokens", Smilies = "Smileys")
    relabel <- intersect(names(labels), names(shown))
    names(shown)[match(relabel, names(shown))] <- labels[relabel]
    shown
  })
  page <- shiny::reactiveVal(1L)
  size <- shiny::reactive(if (is.null(input$page_size)) 15L else as.integer(input$page_size))
  pages <- shiny::reactive(max(1L, ceiling(nrow(records()) / size())))
  shiny::observeEvent(list(selected(), input$search, input$columns, input$table_order, size()), page(1L))
  shiny::observeEvent(input$previous, page(max(1L, page() - 1L)))
  shiny::observeEvent(input$next_page, page(min(pages(), page() + 1L)))
  session <- shiny::getDefaultReactiveDomain()
  shiny::observe({
    shiny::req(identical(input$section, "dataset"))
    session$sendCustomMessage("whatsr-page-buttons", list(first = page() <= 1L, last = page() >= pages()))
  })
  output$page_info <- shiny::renderText(paste0("Page ", page(), " of ", pages(),
                                              " \u00b7 ", chat_explorer_number(nrow(records())), " messages"))
  output$records <- shiny::renderTable({
    result <- records()
    shiny::validate(shiny::need(nrow(result) > 0L, "No messages match this search and selection."))
    first <- (page() - 1L) * size() + 1L
    first <- min(first, nrow(result))
    result[seq.int(first, min(nrow(result), first + size() - 1L)), , drop = FALSE]
  }, striped = TRUE, spacing = "s", digits = 0, na = "")
}
