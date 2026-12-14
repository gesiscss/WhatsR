chat_explorer_plots <- function() {
  count_styles <- c("Frequency" = "bar", "Compare by sender" = "splitbar",
                    "Cumulative" = "cumsum", "Weekday \u00d7 hour" = "heatmap")
  list(
    "Messages" = list(fun = plot_messages, group = "Conversation", icon = "comment",
      styles = c("Cumulative" = "cumsum", "By sender" = "bar",
                 "Weekday \u00d7 hour" = "heatmap", "Share of messages" = "pie"),
      preview = list(plot = "bar")),
    "Tokens over time" = list(fun = plot_tokens_over_time, group = "Conversation", icon = "chart-line",
      styles = c("Cumulative" = "cumsum", "Per message" = "alltime",
                 "By year" = "year", "By month of year" = "month", "By weekday" = "day",
                 "By hour" = "hour", "Weekday \u00d7 hour" = "heatmap"),
      preview = list(plot = "cumsum")),
    "Message length" = list(fun = plot_tokens, group = "Conversation", icon = "align-left",
      styles = c("Box plot" = "box", "Violin" = "violin", "Total by sender" = "bar",
                 "Cumulative" = "cumsum"), preview = list(plot = "box")),
    "Reply times" = list(fun = plot_replytimes, group = "Conversation", icon = "clock",
      styles = c("Box plot" = "box", "Weekday \u00d7 hour" = "heatmap"),
      preview = list(plot = "box", type = "replytime", aggregate_sessions = TRUE)),
    "Emoji" = list(fun = plot_emoji, group = "Message features", icon = "face-smile",
      styles = count_styles, field = "EmojiDescriptions", selector = "emoji_vec",
      preview = list(plot = "bar")),
    "Smileys" = list(fun = plot_smilies, group = "Message features", icon = "face-grin",
      styles = count_styles, field = "Smilies", selector = "smilie_vec", preview = list(plot = "bar")),
    "Links" = list(fun = plot_links, group = "Message features", icon = "link",
      styles = count_styles, field = "URL", selector = "link_vec",
      preview = list(plot = "bar", use_domains = TRUE)),
    "Media" = list(fun = plot_media, group = "Message features", icon = "image",
      styles = count_styles, field = "Media", selector = "media_vec", preview = list(plot = "bar")),
    "Locations" = list(fun = plot_locations, group = "Message features", icon = "location-dot",
      raw = TRUE, widget = "map", preview = list()),
    "Network" = list(fun = plot_network, group = "Networks", icon = "diagram-project",
      widget = "network", preview = list(network_mode = "reply")),
    "Word cloud" = list(fun = plot_wordcloud, group = "Language", icon = "cloud",
      raw = TRUE, preview = list(remove_stops = "off", min_occur = 1)),
    "Keyword dispersion" = list(fun = plot_lexical_dispersion, group = "Language", icon = "magnifying-glass",
      raw = TRUE, preview = list(x_axis = "time"))
  )
}

chat_explorer_chart_choices <- function(plots, view) {
  available <- plots[!vapply(plots, function(spec) isTRUE(spec$raw) && view != "raw", logical(1L))]
  groups <- vapply(available, function(spec) spec$group, character(1L))
  split(names(available), factor(groups, levels = unique(groups)))
}

chat_explorer_field_values <- function(data, field, domains = TRUE) {
  values <- as.character(unlist(data[[field]], use.names = FALSE))
  values <- values[!is.na(values) & nzchar(values)]
  if (field == "Media") values <- media_plot_extensions(values)
  if (field == "URL" && domains) values <- plot_link_domains(values)
  as.character(values[!is.na(values) & nzchar(values)])
}

chat_explorer_feature_counts <- function(data, field, domains) {
  counts <- table(chat_explorer_field_values(data, field, domains))
  counts[order(-as.integer(counts), names(counts))]
}

chat_explorer_feature_settings <- function(name, spec, data, read, counts, domains) {
  style <- read("plot", unname(spec$styles[1L]))
  args <- if (name == "Links") {
    list(use_domains = domains,
         exclude_long = if (isTRUE(read("limit_length", TRUE))) read("exclude_long", 50) else NA_real_)
  } else list()
  picked <- read("categories", character())
  if (length(picked)) counts <- counts[names(counts) %in% picked]
  if (name == "Links" && style == "bar" && !is.na(args$exclude_long)) {
    counts <- counts[nchar(names(counts)) <= args$exclude_long]
  }
  if (!length(counts)) {
    message <- if (length(picked)) "No selected categories match the current settings." else
      if (name == "Media") "No media file types are available for this selection." else
        "No matching categories are available for this selection."
    return(list(args = args, error = message, note = ""))
  }

  visible <- length(counts)
  note <- character()
  senders <- max(1L, length(unique(stats::na.omit(data$Sender))))
  if (style == "bar") {
    limit <- read("frequency_limit", "auto")
    budget <- 15L
    if (limit == "auto" && !length(picked) && visible > budget) {
      counts <- utils::head(counts, budget)
      picked <- names(counts)
      visible <- length(counts)
      args$min_occur <- as.integer(utils::tail(counts, 1L))
      note <- sprintf("Auto shows %d categories with at least %d occurrences", visible, args$min_occur)
    }
  } else if (style == "splitbar") {
    limit <- read("comparison_limit", "auto")
    # Keep the number of bars readable even when there are many senders.
    budget <- min(15L, max(2L, floor(96L / senders)))
    if (limit == "auto" && !length(picked) && visible > budget) {
      args$top <- budget
      visible <- budget
      note <- sprintf("Auto shows the top %d categories", budget)
    }
    if (limit == "top") {
      args$top <- read("top", 15L)
      visible <- min(visible, args$top, na.rm = TRUE)
    }
  } else limit <- "all"
  if (limit == "min") {
    args$min_occur <- read("min_occur", 1L)
    visible <- sum(counts >= args$min_occur, na.rm = TRUE)
  }
  if (length(picked)) args[[spec$selector]] <- names(counts)

  if (name == "Emoji" && style %in% c("bar", "splitbar")) {
    size <- read("emoji_size", NA_real_)
    if (is.na(size)) {
      slots <- max(1L, visible * if (style == "splitbar") senders else 1L)
      size <- round(2 * max(2.5, min(9, 24 / sqrt(slots)))) / 2
      note <- c(note, sprintf("Auto emoji size %g mm", size))
    }
    args$emoji_size <- size
  }
  list(args = args, note = paste(note, collapse = " \u00b7 "))
}

chat_explorer_category_list <- function(id, counts, selected, query, glyphs = NULL) {
  t <- shiny::tags
  values <- union(names(counts), selected)
  labels <- values
  if (!is.null(glyphs)) {
    labels <- gsub("_", " ", sub("^Emoji_", "", values))
    emoji <- unname(glyphs[sub("^Emoji_", "", values)])
    has_glyph <- !is.na(emoji) & nzchar(emoji)
    labels[has_glyph] <- paste(emoji[has_glyph], labels[has_glyph])
  }
  names(labels) <- values
  query <- trimws(query)
  matches <- names(counts)
  if (nzchar(query)) {
    matches <- matches[stringi::stri_detect_fixed(labels[matches], query, case_insensitive = TRUE)]
  }
  shown <- union(utils::head(matches, 40L), selected)
  if (!length(shown)) {
    return(t$p(class = "category-note", if (nzchar(query)) "No categories match your search." else
      "No categories in this selection."))
  }
  amounts <- as.integer(counts[shown])
  amounts[is.na(amounts)] <- 0L
  choices <- lapply(seq_along(shown), function(i) {
    t$span(class = "category-choice", title = labels[[shown[i]]],
      t$span(class = "category-name", labels[[shown[i]]]),
      t$span(class = "category-count", chat_explorer_number(amounts[i])))
  })
  shiny::tagList(
    shiny::checkboxGroupInput(id, "Include categories", choiceNames = choices, choiceValues = shown,
                              selected = selected),
    if (length(matches) > 40L) t$p(class = "category-note",
      sprintf("Showing 40 of %s. Search for more.", chat_explorer_number(length(matches))))
  )
}

chat_explorer_plot_controls <- function(name, spec, id, read, view, has_aliases) {
  t <- shiny::tags
  select <- function(key, label, choices, default = unname(choices[1L])) {
    shiny::selectInput(id(key), label, choices, selected = read(key, default))
  }
  number <- function(key, label, default, min = 0, step = 1) {
    shiny::numericInput(id(key), label, read(key, default), min = min, step = step)
  }
  text <- function(key, label, default = "", placeholder = NULL) {
    shiny::textInput(id(key), label, value = read(key, default), placeholder = placeholder)
  }
  check <- function(key, label, default = FALSE) {
    shiny::checkboxInput(id(key), label, value = isTRUE(read(key, default)))
  }
  style_is <- function(values) {
    choices <- paste(sprintf("'%s'", values), collapse = ",")
    sprintf("[%s].includes(input['%s'])", choices, id("plot"))
  }
  when <- function(key, value) sprintf("input['%s'] === '%s'", id(key), value)
  features <- stats::setNames(names(network_timeline_metrics), network_timeline_metrics)
  limits <- c("Automatic" = "auto", "Minimum occurrences" = "min", "Show all" = "all")

  shiny::tagList(
    if (length(spec$styles)) select("plot", "Chart style", spec$styles),
    if (!is.null(spec$field)) shiny::tagList(
      t$details(class = "chart-options category-options",
        t$summary("Categories", shiny::textOutput("category_status", inline = TRUE)),
        shiny::textInput(id("category_search"), "Find categories", placeholder = "Search categories"),
        t$div(class = "category-list", shiny::uiOutput("category_choices")),
        shiny::uiOutput("category_actions")),
      shiny::conditionalPanel(
        if (name == "Links" && view == "raw") "true" else style_is(c("bar", "splitbar")),
        t$details(class = "chart-options",
          t$summary("Display options"),
          if (name == "Links" && view == "raw") check("use_domains", "Group links by domain", TRUE),
          shiny::conditionalPanel(style_is("bar"),
            select("frequency_limit", "Category limit", limits),
            if (name == "Links") shiny::tagList(
              check("limit_length", "Limit link length", TRUE),
              shiny::conditionalPanel(sprintf("input['%s'] === true", id("limit_length")),
                number("exclude_long", "Maximum link length (characters)", 50, min = 1)))),
          shiny::conditionalPanel(style_is("splitbar"),
            select("comparison_limit", "Category limit", c(limits, "Top categories" = "top")),
            shiny::conditionalPanel(when("comparison_limit", "top"),
              number("top", "Number of categories", 15, min = 1))),
          shiny::conditionalPanel(sprintf("(%s && %s) || (%s && %s)",
              style_is("bar"), when("frequency_limit", "min"),
              style_is("splitbar"), when("comparison_limit", "min")),
            number("min_occur", "Minimum occurrences", 1, min = 1)),
          if (name == "Emoji") shiny::conditionalPanel(style_is(c("bar", "splitbar")),
            number("emoji_size", "Emoji size in mm (blank for Auto)", "", min = 1, step = 0.5)),
          shiny::textOutput("feature_hint")))),
    switch(name,
      "Tokens over time" = if (view == "raw" && has_aliases)
        select("names_col", "Sender labels", c("Original names" = "Sender", "Anonymized names" = "Sender_anon")),
      "Reply times" = shiny::tagList(
        select("type", "Measure", c("Time to reply" = "replytime", "Time until response" = "reactiontime")),
        check("aggregate_sessions", "Combine consecutive messages by sender", TRUE)),
      "Network" = shiny::tagList(
        select("network_mode", "Show", c("Replies" = "reply", "Mentions" = "mention",
                                         "Activity over time" = "timeline")),
        shiny::conditionalPanel(when("network_mode", "reply"),
          select("edge", "Edge weight", c("Replies" = "n", features))),
        shiny::conditionalPanel(when("network_mode", "timeline"),
          select("step", "Playback step", c("Day" = "day", "Message" = "message")),
          t$div(class = "edge-options",
            shiny::checkboxGroupInput(id("edges"), "Edge features", features,
                                      selected = read("edges", "TokCount")))),
        shiny::conditionalPanel(sprintf("input['%s'] !== 'mention'", id("network_mode")),
          check("collapse_sessions", "Combine consecutive messages by sender"))),
      "Locations" = shiny::tagList(
        shiny::sliderInput(id("mapzoom"), "Zoom for a single location", 0, 18, read("mapzoom", 5)),
        check("jitter", "Jitter coordinates"),
        shiny::conditionalPanel(sprintf("input['%s'] === true", id("jitter")),
          number("jitter_value", "Jitter amount (degrees)", 0.02, step = 0.01),
          number("jitter_seed", "Random seed", 12345, min = -2147483647))),
      "Word cloud" = shiny::tagList(
        check("comparison", "Compare by sender"),
        select("remove_stops", "Remove common words", c("Off" = "off", "English" = "english", "German" = "german")),
        number("min_occur", "Minimum occurrences", 1, min = 1),
        number("font_size", "Relative text size", 10, min = 1, step = 0.5),
        shiny::conditionalPanel(sprintf("input['%s'] !== true", id("comparison")),
          number("max_words", "Maximum words", 100, min = 1)),
        shiny::conditionalPanel(sprintf("input['%s'] === true", id("comparison")),
          number("max_words_per_sender", "Maximum words per sender", 20, min = 1))),
      "Keyword dispersion" = shiny::tagList(
        text("keywords", "Keywords (comma-separated)", "hello, world"),
        select("x_axis", "Horizontal axis", c("Time" = "time", "Position" = "position"))))
  )
}

chat_explorer_plot_args <- function(name, spec, data, read, view, feature_settings = NULL) {
  shiny::validate(shiny::need(nrow(data) > 0L, "No messages match the shared filters."))
  # The R plotting functions require a nonzero time range, even for one message.
  period <- range(data$DateTime) + c(-1, 1)
  args <- list(data = data, starttime = format(period[1L], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
               endtime = format(period[2L], "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  style <- read("plot", unname(spec$styles[1L]))
  if (length(spec$styles)) args$plot <- style

  if (!is.null(spec$field)) {
    if (is.null(feature_settings)) {
      domains <- view != "raw" || isTRUE(read("use_domains", TRUE))
      counts <- chat_explorer_feature_counts(data, spec$field, domains)
      feature_settings <- chat_explorer_feature_settings(name, spec, data, read, counts, domains)
    }
    shiny::validate(shiny::need(is.null(feature_settings$error), feature_settings$error))
    args <- c(args, feature_settings$args)
  }
  fields <- switch(name,
    "Tokens over time" = {
      labels <- read("names_col", "Sender")
      if (view == "raw" && labels %in% names(data)) list(names_col = labels)
    },
    "Reply times" = list(type = read("type", "replytime"), aggregate_sessions = read("aggregate_sessions", TRUE)),
    "Network" = switch(read("network_mode", "reply"),
      reply = list(edgetype = read("edge", "n"), collapse_sessions = read("collapse_sessions", FALSE)),
      mention = list(network_type = "mention"),
      timeline = {
        edges <- read("edges", "TokCount")
        shiny::validate(shiny::need(length(edges) > 0L, "Choose at least one edge feature."))
        list(mode = "timeline", edgetype = edges, step = read("step", "day"),
             collapse_sessions = read("collapse_sessions", FALSE))
      }),
    "Locations" = list(mapzoom = read("mapzoom", 5),
      jitter_value = if (isTRUE(read("jitter", FALSE))) read("jitter_value", 0.02) else NA_real_,
      jitter_seed = read("jitter_seed", 12345)),
    "Word cloud" = {
      stop <- read("remove_stops", "off")
      list(comparison = read("comparison", FALSE), remove_stops = stop != "off",
           stop = if (stop == "off") "english" else stop, min_occur = read("min_occur", 1),
           font_size = read("font_size", 10), max_words = read("max_words", 100),
           max_words_per_sender = read("max_words_per_sender", 20))
    },
    "Keyword dispersion" = {
      keywords <- trimws(strsplit(read("keywords", "hello, world"), ",", fixed = TRUE)[[1L]])
      keywords <- unique(keywords[nzchar(keywords)])
      shiny::validate(shiny::need(length(keywords) > 0L, "Enter at least one keyword."))
      list(keywords = keywords, x_axis = read("x_axis", "time"), plot = FALSE)
    })
  c(args, fields)
}

chat_explorer_plot_outputs <- function(input, output, session, selected, displayed, view, active, plots) {
  chart <- shiny::reactive({
    spec <- plots[[active()$name]]
    shiny::req(!isTRUE(spec$raw) || view() == "raw")
    spec
  })
  id <- function(key) paste0("chart_", active()$revision, "_", key)
  read <- function(key, default) {
    input_id <- if (key == "categories") category_id() else id(key)
    value <- input[[input_id]]
    if (is.null(value)) value <- active()$preset[[key]]
    if (is.null(value)) default else value
  }
  domains <- shiny::reactive(view() != "raw" || isTRUE(read("use_domains", TRUE)))
  category_id <- function() paste(id("categories"), view(), if (domains()) "grouped" else "full", sep = "_")
  counts <- shiny::reactive({
    field <- chart()$field
    shiny::req(!is.null(field))
    chat_explorer_feature_counts(selected(), field, domains())
  })
  settings <- shiny::reactive({
    spec <- chart()
    if (is.null(spec$field)) return(NULL)
    chat_explorer_feature_settings(active()$name, spec, selected(), read, counts(), domains())
  })
  emoji_labels <- shiny::reactive({
    file <- system.file("extdata", "parser", "EmojiDictionary.csv", package = "WhatsR", mustWork = TRUE)
    dict <- utils::read.csv(file, fileEncoding = "UTF-8", colClasses = "character")
    stats::setNames(dict$R.native, dict$Desc)
  })

  output$chart_heading <- shiny::renderUI(shiny::tags$h2(active()$name))
  output$plot_controls <- shiny::renderUI({
    chat_explorer_plot_controls(active()$name, chart(), id,
      function(key, default) shiny::isolate(read(key, default)), view(),
      "Sender_anon" %in% displayed())
  })
  output$category_status <- shiny::renderText({
    choice <- read("categories", character())
    if (length(choice)) paste(length(choice), "selected") else "All"
  })
  output$category_choices <- shiny::renderUI({
    shiny::req(identical(input$section, "plots"))
    choice <- shiny::isolate(read("categories", character()))
    glyphs <- if (identical(chart()$field, "EmojiDescriptions")) emoji_labels() else NULL
    chat_explorer_category_list(category_id(), counts(), choice, read("category_search", ""), glyphs)
  })
  output$category_actions <- shiny::renderUI({
    if (length(read("categories", character()))) shiny::actionButton("use_all_categories", "Use all categories")
  })
  shiny::observeEvent(input$use_all_categories, {
    shiny::req(!is.null(chart()$field))
    shiny::updateCheckboxGroupInput(session, category_id(), selected = character())
  })
  output$feature_hint <- shiny::renderText({
    shiny::req(identical(input$section, "plots"))
    settings()$note
  })
  # Native details can open without a Shiny visibility event.
  for (field in c("category_choices", "category_actions", "feature_hint")) {
    shiny::outputOptions(output, field, suspendWhenHidden = FALSE)
  }
  output$plot_area <- shiny::renderUI({
    widget <- chart()$widget
    if (identical(widget, "network")) {
      # Recreate the widget on mode changes so a running timeline is detached.
      shiny::tags$div(`data-network-mode` = read("network_mode", "reply"),
                      visNetwork::visNetworkOutput("network", height = "585px"))
    } else if (identical(widget, "map")) {
      shiny::validate(shiny::need(requireNamespace("leaflet", quietly = TRUE),
                                  "Install leaflet to render location maps."))
      leaflet::leafletOutput("map", height = "550px")
    } else shiny::imageOutput("plot_image", height = "auto")
  })

  visual <- shiny::reactive({
    shiny::req(identical(input$section, "plots"))
    args <- chat_explorer_plot_args(active()$name, chart(), selected(), read, view(), settings())
    result <- tryCatch(do.call(chart()$fun, args), error = identity)
    if (inherits(result, "error")) shiny::validate(conditionMessage(result))
    shiny::validate(shiny::need(!is.null(result), "No data for this visualization in the current selection."))
    result
  })

  output$plot_image <- shiny::renderImage({
    shiny::req(is.null(chart()$widget))
    path <- tempfile(fileext = ".png")
    width <- session$clientData$output_plot_image_width
    if (is.null(width) || !is.finite(width) || width < 100) width <- 850
    width <- min(width, 1800)
    ragg::agg_png(path, width = width, height = 565, res = 96, scaling = 1)
    device <- grDevices::dev.cur()
    completed <- FALSE
    on.exit({
      grDevices::dev.off(device)
      if (!completed) unlink(path)
    }, add = TRUE)
    result <- tryCatch({ print(visual()); NULL }, error = identity)
    # Preserve Shiny's validation states, including messages from empty selections.
    if (inherits(result, "shiny.silent.error")) stop(result)
    if (inherits(result, "error")) shiny::validate(conditionMessage(result))
    completed <- TRUE
    list(src = path, contentType = "image/png", width = width, alt = active()$name)
  }, deleteFile = TRUE)
  output$network <- visNetwork::renderVisNetwork({
    shiny::req(identical(chart()$widget, "network"))
    visual()
  })
  if (requireNamespace("leaflet", quietly = TRUE)) output$map <- leaflet::renderLeaflet({
    shiny::req(identical(chart()$widget, "map"))
    visual()
  })
}
