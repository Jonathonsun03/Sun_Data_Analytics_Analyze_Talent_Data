dash_portfolio_format <- function(values, info) {
  switch(info$format[[1]],
    currency = scales::dollar(values, accuracy = 0.01),
    duration = paste0(scales::comma(values, accuracy = 0.1), " sec"),
    percent = scales::percent(values / 100, accuracy = 0.1),
    scales::comma(values, accuracy = 0.1)
  )
}

dash_portfolio_axis <- function(info, values) {
  info$axis_label <- info$label
  dashboard_individual_video_axis_config(info, values)
}

dash_plotly_portfolio <- function(data, x_info, y_info, colors, animate = FALSE) {
  date_axis <- is.null(x_info)
  data <- dplyr::arrange(data, .data$snapshot_date)
  data$hover <- paste0(
    "<b>", htmltools::htmlEscape(data$talent), "</b><br>",
    data$snapshot_date, "<br>", y_info$label, " · ", dash_portfolio_format(data$y_value, y_info)
  )
  if (!date_axis) {
    data$hover <- paste0(data$hover, "<br>", x_info$label, " · ", dash_portfolio_format(data$x_value, x_info))
  }
  chart <- plotly::plot_ly()
  for (name in unique(data$talent)) {
    rows <- data[data$talent == name, , drop = FALSE]
    chart <- plotly::add_trace(
      chart, type = "scatter", mode = if (date_axis || animate) "lines+markers" else "markers",
      x = if (date_axis) rows$snapshot_date else rows$x_value,
      y = rows$y_value, text = rows$hover, hoverinfo = "text",
      name = htmltools::htmlEscape(name), legendgroup = name,
      opacity = if (animate) 0.4 else 1,
      marker = list(color = colors[[name]], size = if (date_axis || animate) 5 else 13),
      line = if (date_axis || animate) list(color = colors[[name]], width = 2),
      inherit = FALSE
    )
  }
  if (animate) chart <- dash_plotly_portfolio_frames(chart, data, colors)
  plotly::layout(
    chart,
    xaxis = if (date_axis) list(type = "date") else dash_portfolio_axis(x_info, data$x_value),
    yaxis = dash_portfolio_axis(y_info, data$y_value),
    legend = list(orientation = "h", y = 1.04, yanchor = "bottom"),
    hovermode = "closest",
    margin = list(l = 65, r = 25, t = 40, b = if (animate) 110 else 60)
  ) %>%
    plotly::config(displaylogo = FALSE, responsive = TRUE)
}

dash_plotly_portfolio_frames <- function(chart, data, colors) {
  # Give each talent a stable trace position even on days with no paired observation.
  dates <- sort(unique(data$snapshot_date))
  for (name in unique(data$talent)) {
    rows <- data[data$talent == name, , drop = FALSE]
    positions <- match(dates, rows$snapshot_date)
    # Plotly drops NA coordinates before splitting frames. Keep a hidden marker
    # at a known coordinate to preserve the trace slot on missing dates.
    frames <- rows[replace(positions, is.na(positions), 1L), , drop = FALSE]
    frames$size <- ifelse(is.na(positions), 0, 16)
    frames$hover[is.na(positions)] <- ""
    frames$day <- format(dates, "%Y-%m-%d")
    chart <- plotly::add_trace(
      chart, data = frames, type = "scatter", mode = "markers",
      x = ~x_value, y = ~y_value, frame = ~day, text = ~hover,
      name = htmltools::htmlEscape(name), legendgroup = name,
      hoverinfo = "text", showlegend = FALSE, inherit = FALSE,
      marker = list(color = colors[[name]], size = ~size, line = list(color = "white", width = 2))
    )
  }
  chart %>%
    plotly::animation_opts(frame = 650, transition = 0, redraw = FALSE) %>%
    plotly::animation_slider(currentvalue = list(prefix = "Snapshot  ")) %>%
    plotly::animation_button(x = 1, xanchor = "right", y = 0, yanchor = "top")
}

dash_plotly_portfolio_ranks <- function(data, label, colors) {
  rows <- dplyr::arrange(data, .data$score)
  plotly::plot_ly(
    rows, type = "bar", orientation = "h", x = ~score, y = ~talent,
    marker = list(color = unname(colors[rows$talent])),
    hovertemplate = "%{y}<br>%{x:,.2f}<extra></extra>"
  ) %>%
    plotly::layout(
      xaxis = list(title = label, automargin = TRUE),
      yaxis = list(automargin = TRUE, categoryorder = "array", categoryarray = rows$talent),
      margin = list(t = 12, r = 25)
    ) %>%
    plotly::config(displaylogo = FALSE)
}
