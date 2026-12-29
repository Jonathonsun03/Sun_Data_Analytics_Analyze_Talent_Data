dash_ui_portfolio_filters <- function(choices, bounds) {
  periods <- dashboard_snapshot_ranges
  periods[is.na(periods)] <- "all"
  htmltools::tagList(
    shiny::selectizeInput("talent_codes", "Talents", choices, selected = unname(choices), multiple = TRUE),
    shiny::actionLink("select_all", "Select all"),
    shiny::actionLink("clear", "Clear selection", class = "ms-3"),
    shiny::selectInput(
      "period", "Period",
      c(periods, "Last year" = "365", "Custom dates" = "custom"),
      selected = "90"
    ),
    shiny::conditionalPanel(
      "input.period === 'custom'",
      shiny::dateRangeInput(
        "snapshot_dates", "Snapshot dates", start = max(bounds[1], bounds[2] - 89),
        end = bounds[2], min = bounds[1], max = bounds[2], separator = " to "
      ),
      dash_ui_snapshot_ranges()
    ),
    shiny::selectInput(
      "content_type", "Content type",
      c("All content" = "all", "Live streams" = "live", "Videos" = "video", "Shorts" = "short")
    ),
    shiny::actionButton("apply", "Apply filters", class = "btn-primary w-100"),
    shiny::uiOutput("applied")
  )
}

dash_ui_portfolio_session <- function(input, output, session, database_path) {
  catalog <- dashboard_unified_talent_catalog(database_path)
  access <- dashboard_try(dashboard_access_context(session$request, catalog$talent_code))
  choices <- dashboard_authorized_talent_choices(catalog, access)
  if (anyDuplicated(names(choices))) names(choices) <- paste(names(choices), choices)
  allowed <- catalog[catalog$talent_code %in% choices, ]
  dates <- c(allowed$earliest_analytics_snapshot_date, allowed$latest_analytics_snapshot_date)
  bounds <- if (any(is.finite(dates))) range(dates, na.rm = TRUE)
  output$portfolio_filters <- shiny::renderUI({
    shiny::validate(
      shiny::need(length(choices) > 0, "No talents are assigned to this account."),
      shiny::need(length(bounds) == 2, "No snapshots are available yet.")
    )
    dash_ui_portfolio_filters(choices, bounds)
  })
  shiny::observeEvent(input$select_all, {
    shiny::updateSelectizeInput(session, "talent_codes", selected = unname(choices))
  })
  shiny::observeEvent(input$clear, {
    shiny::updateSelectizeInput(session, "talent_codes", selected = character())
  })
  selected_bounds <- shiny::reactive({
    selected <- allowed[allowed$talent_code %in% input$talent_codes, ]
    dates <- c(selected$earliest_analytics_snapshot_date, selected$latest_analytics_snapshot_date)
    shiny::req(any(is.finite(dates)))
    list(min = min(dates, na.rm = TRUE), max = max(dates, na.rm = TRUE))
  })
  dashboard_bind_snapshot_ranges(input, session, selected_bounds)
  filters <- shiny::reactive({
    shiny::req(input$period, input$content_type)
    codes <- input$talent_codes
    shiny::validate(shiny::need(length(codes) && all(codes %in% choices), "Select a talent to compare."))
    limits <- selected_bounds()
    window <- switch(input$period,
      custom = input$snapshot_dates,
      all = c(limits$min, limits$max),
      c(max(limits$min, limits$max - as.numeric(input$period) + 1), limits$max)
    )
    shiny::validate(shiny::need(
      length(window) == 2 && all(is.finite(window)) && window[1] <= window[2],
      "Choose a start and end date."
    ))
    selected <- choices[choices %in% codes]
    list(
      talents = tibble::tibble(talent_code = unname(selected), talent = names(selected)),
      dates = window, type = input$content_type
    )
  }) %>% shiny::bindEvent(input$apply, ignoreNULL = FALSE)
  output$applied <- shiny::renderUI({
    f <- filters()
    shiny::helpText(paste(nrow(f$talents), "selected ·", f$type),
                    htmltools::tags$br(), paste(f$dates, collapse = " – "))
  })
  list(filters = filters, access = access,
       colors = stats::setNames(grDevices::hcl.colors(length(choices), "Dark 3"), names(choices)))
}

dash_ui_portfolio_cards <- function(history, published) {
  first <- dplyr::slice_min(history, snapshot_date, by = talent_code, with_ties = FALSE)
  last <- dplyr::slice_max(history, snapshot_date, by = talent_code, with_ties = FALSE)
  paired <- last$snapshot_date > first$snapshot_date
  total <- dash_metric_portfolio_total
  number <- function(x) if (is.finite(x)) scales::comma(x, accuracy = 1) else "—"
  dollars <- function(x) if (is.finite(x)) scales::dollar(x) else "—"
  card <- function(title, value, note) {
    htmltools::div(class = "portfolio-kpi", title, htmltools::tags$strong(value),
                   htmltools::tags$small(note))
  }
  change <- function(metric) total((last[[metric]] - first[[metric]])[paired])
  average <- function(rows) total(rows$views) / total(rows$measured)
  delta <- average(last[paired, ]) / average(first[paired, ]) - 1
  htmltools::div(
    class = "portfolio-kpis",
    card("Total views", number(total(last$views)), paste(number(change("views")), "change")),
    card("Est. revenue", dollars(total(last$revenue)), paste(dollars(change("revenue")), "change")),
    card("Watch hours", number(total(last$watch_hours)), paste(number(change("watch_hours")), "change")),
    card("Subscriptions", number(change("subscribers_gained")), "Video-page gains"),
    card("Published", number(published), "During period"),
    card("Views per video", number(average(last)),
         if (is.finite(delta)) paste(scales::percent(delta, accuracy = 0.1), "change") else "—")
  )
}

dash_ui_portfolio_table <- function(data, escape = TRUE) {
  widget <- DT::datatable(
    data, rownames = FALSE, extensions = "Buttons", escape = escape,
    options = dt_default_options(scroll_x = TRUE, options = list(order = list()))
  )
  numeric_columns <- which(vapply(data, is.numeric, logical(1)))
  DT::formatRound(widget, numeric_columns, digits = 3)
}
