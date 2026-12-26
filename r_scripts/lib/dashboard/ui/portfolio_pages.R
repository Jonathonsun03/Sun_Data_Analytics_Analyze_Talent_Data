dash_ui_portfolio_overview <- function(input, output, history, dataset, colors, info) {
  output$cards <- shiny::renderUI(dash_ui_portfolio_cards(history(), dataset()$published))
  output$trend <- plotly::renderPlotly({
    shiny::req(input$trend_metric %in% dash_metric_portfolio_additive())
    metric <- info(input$trend_metric)
    combined <- identical(input$scope, "portfolio")
    rows <- dash_metric_portfolio_trend(history(), metric$metric, combined)
    rows <- rows[is.finite(rows$y_value), ]
    shiny::validate(shiny::need(nrow(rows) > 0, "No shared observations. Try viewing by talent."))
    dash_plotly_portfolio(rows, NULL, metric, c(colors, Portfolio = "#17665e"))
  })
}

dash_ui_portfolio_comparison <- function(input, output, history, talents, colors, info, filters) {
  comparison <- shiny::reactive({
    metric <- info(input$rank_metric)
    results <- dash_metric_portfolio_comparison(history(), metric$metric, talents())
    shiny::req(input$rank_mode %in% c("value", "gain", "growth"))
    dplyr::mutate(results, score = .data[[input$rank_mode]]) %>%
      dplyr::arrange(dplyr::desc(.data$score))
  })
  output$rankings <- plotly::renderPlotly({
    data <- dplyr::filter(comparison(), is.finite(.data$score))
    shiny::validate(shiny::need(nrow(data) > 0, "No observations for this comparison."))
    unit <- switch(input$rank_mode, growth = " · growth (%)", gain = " · change", "")
    dash_plotly_portfolio_ranks(data, paste0(info(input$rank_metric)$label, unit), colors)
  })
  output$comparison <- DT::renderDT({
    comparison() %>%
      dplyr::transmute(
        Talent = dashboard_creator_cells(talent_code, talent, filters()$dates),
        From = start, Through = snapshot_date,
        Initial = baseline, Latest = value, Change = gain, `Growth %` = growth, `Per day` = daily
      ) %>%
      dash_ui_portfolio_table(escape = -1L)
  }, server = FALSE)
}

dash_ui_portfolio_growth <- function(input, output, history, talents, colors, info) {
  output$growth <- plotly::renderPlotly({
    shiny::req(input$growth_metric %in% dash_metric_portfolio_additive())
    metric <- info(input$growth_metric)
    mode <- input$growth_mode
    shiny::req(mode %in% c("gain", "growth", "indexed", "daily"))
    data <- dash_metric_portfolio_growth(history(), metric$metric)
    data$y_value <- data[[mode]]
    data <- data[is.finite(data$y_value), ]
    shiny::validate(shiny::need(nrow(data) > 0, "Choose a longer period or another metric."))
    if (mode == "growth") metric$format <- "percent"
    if (mode == "indexed") metric$format <- "number"
    metric$label <- paste(metric$label, switch(mode, gain = "change", growth = "growth",
                                              indexed = "index", daily = "change per day"))
    dash_plotly_portfolio(data, NULL, metric, colors)
  })
  output$contribution <- DT::renderDT({
    shiny::req(input$growth_metric %in% dash_metric_portfolio_additive())
    metric <- info(input$growth_metric)
    dash_metric_portfolio_comparison(history(), metric$metric, talents()) %>%
      dplyr::arrange(dplyr::desc(gain)) %>%
      dplyr::transmute(
        Talent = talent, From = start, Through = snapshot_date, Change = gain,
        `Share of portfolio change %` = share, `Growth %` = growth, `Change per day` = daily
      ) %>%
      dash_ui_portfolio_table()
  }, server = FALSE)
}

dash_ui_portfolio_builder <- function(input, output, history, colors, info) {
  output$x_definition <- shiny::renderText(info(input$plot_x)$definition)
  output$y_definition <- shiny::renderText(info(input$plot_y)$definition)
  paths <- shiny::reactive(identical(input$plot_mode, "history"))
  pairs <- shiny::reactive({
    data <- history()
    if (!paths()) data <- dplyr::slice_max(data, snapshot_date, by = talent_code, with_ties = FALSE)
    result <- dash_metric_portfolio_pairs(data, info(input$plot_x)$metric, info(input$plot_y)$metric)
    shiny::validate(shiny::need(nrow(result) > 0, "No paired observations for these variables."))
    result
  })
  output$scatter <- plotly::renderPlotly({
    animate <- paths() && dplyr::n_distinct(pairs()$snapshot_date) > 1
    dash_plotly_portfolio(pairs(), info(input$plot_x), info(input$plot_y), colors, animate)
  })
  output$statistics <- DT::renderDT({
    summary <- dash_metric_portfolio_statistics(pairs(), paths())
    for (stat in c("Mean", "Median")) {
      x <- paste(stat, "X")
      y <- paste(stat, "Y")
      summary[[x]] <- dash_portfolio_format(summary[[x]], info(input$plot_x))
      summary[[y]] <- dash_portfolio_format(summary[[y]], info(input$plot_y))
    }
    DT::datatable(summary, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE)) %>%
      DT::formatRound("Pearson r", digits = 3)
  })
}

dash_ui_portfolio_content <- function(input, output, content, colors) {
  breakdown <- shiny::reactive({
    dimension <- input$dimension
    shiny::req(dimension %in% c("content_type", "weekday", "topic", "collaboration"))
    dash_metric_portfolio_content(content(), dimension)
  })
  output$content_table <- DT::renderDT(dash_ui_portfolio_table(breakdown()), server = FALSE)
  output$content_chart <- plotly::renderPlotly({
    data <- breakdown()
    metric <- input$content_metric
    shiny::req(metric %in% c("Views", "Videos", "Average views", "Mix %", "Retention %"))
    categories <- data %>%
      dplyr::summarise(total = sum(Videos), .by = Category) %>%
      dplyr::slice_max(total, n = 10, with_ties = FALSE)
    chart <- plotly::plot_ly()
    for (name in unique(data$Talent)) {
      rows <- data[data$Talent == name & data$Category %in% categories$Category, ]
      if (!nrow(rows)) next
      chart <- plotly::add_bars(
        chart, x = rows$Category, y = rows[[metric]], name = htmltools::htmlEscape(name),
        marker = list(color = colors[[name]]), inherit = FALSE
      )
    }
    plotly::layout(
      chart, barmode = "group", yaxis = list(title = metric, automargin = TRUE),
      xaxis = list(automargin = TRUE), legend = list(orientation = "h")
    )
  })
}
