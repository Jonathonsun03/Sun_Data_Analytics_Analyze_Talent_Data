# Individual-video plot and value-card adapters.

dashboard_individual_video_format_value <- function(value, format) {
  if (length(value) == 0 || is.na(value[[1]]) || !is.finite(value[[1]])) {
    return("N/A")
  }
  value <- value[[1]]
  switch(
    format,
    currency = scales::dollar(value, accuracy = 0.01),
    percent = scales::percent(value / 100, accuracy = 0.1),
    duration = paste0(scales::number(value, accuracy = 0.1), " sec"),
    scales::comma(value, accuracy = 0.1)
  )
}

dashboard_individual_video_format_timecode <- function(seconds) {
  seconds <- as.numeric(seconds)
  valid <- is.finite(seconds) & seconds >= 0
  whole <- floor(seconds[valid])
  labels <- rep("Unavailable", length(seconds))
  labels[valid] <- sprintf("%02d:%02d:%02d", whole %/% 3600, whole %% 3600 %/% 60, whole %% 60)
  labels
}

dashboard_individual_video_transcript_table <- function(transcript) {
  if (is.null(transcript) || nrow(transcript) == 0) {
    return(tibble::tibble())
  }
  transcript %>%
    dplyr::transmute(
      Speaker = .data$speaker,
      Timestamp = dashboard_individual_video_format_timecode(.data$seconds),
      Dialogue = .data$dialogue
    )
}

dashboard_individual_video_transcript_activity <- function(
  transcript,
  duration_seconds = NULL,
  bin_seconds = 60
) {
  required_columns <- c("source", "seconds", "end_seconds")
  if (is.null(transcript) ||
      !all(required_columns %in% names(transcript)) ||
      !is.numeric(bin_seconds) || length(bin_seconds) != 1L ||
      !is.finite(bin_seconds) || bin_seconds <= 0) {
    return(tibble::tibble())
  }

  starts <- suppressWarnings(as.numeric(transcript$seconds))
  ends <- suppressWarnings(as.numeric(transcript$end_seconds))
  observed_end <- c(starts, ends)
  observed_end <- observed_end[is.finite(observed_end) & observed_end >= 0]
  duration_seconds <- if (length(duration_seconds) > 0) {
    suppressWarnings(as.numeric(duration_seconds[[1]]))
  } else {
    NA_real_
  }
  if (is.finite(duration_seconds) && duration_seconds >= 0) {
    observed_end <- c(observed_end, duration_seconds)
  }
  if (length(observed_end) == 0) {
    return(tibble::tibble())
  }

  max_seconds <- max(observed_end)
  bin_start <- seq(0, floor(max_seconds / bin_seconds) * bin_seconds, by = bin_seconds)
  activity <- tibble::tibble(
    minute_start = bin_start,
    minute_end = bin_start + bin_seconds,
    chat_messages_per_minute = 0,
    streamer_dialogue_seconds_per_minute = 0
  )

  chat_seconds <- starts[
    transcript$source == "chat" & is.finite(starts) & starts >= 0
  ]
  if (length(chat_seconds) > 0) {
    chat_bin <- pmin(
      floor(chat_seconds / bin_seconds) + 1L,
      nrow(activity)
    )
    counts <- tabulate(chat_bin, nbins = nrow(activity))
    activity$chat_messages_per_minute <- as.numeric(counts) * (60 / bin_seconds)
  }

  subtitle_rows <- transcript$source == "subtitle" &
    is.finite(starts) & starts >= 0 & is.finite(ends) & ends > starts
  intervals <- data.frame(start = starts[subtitle_rows], end = ends[subtitle_rows])
  if (nrow(intervals) == 0) {
    return(activity)
  }

  intervals <- intervals[order(intervals$start, intervals$end), , drop = FALSE]
  # Merge overlapping speech once. Differences of cumulative covered time
  # at bin edges avoid scanning every subtitle again for every minute.
  furthest <- cummax(intervals$end)
  first <- c(TRUE, intervals$start[-1L] > head(furthest, -1L))
  starts <- intervals$start[first]
  ends <- furthest[c(first[-1L], TRUE)]
  edges <- c(bin_start, tail(activity$minute_end, 1L))
  index <- findInterval(edges, starts)
  covered <- c(0, cumsum(ends - starts))[index + 1L]
  active <- index > 0L
  remaining <- pmax(0, ends[index[active]] - edges[active])
  covered[active] <- covered[active] - remaining
  activity$streamer_dialogue_seconds_per_minute <- diff(covered)
  activity
}

dashboard_individual_video_transcript_activity_plot <- function(
  transcript,
  duration_seconds = NULL
) {
  activity <- dashboard_individual_video_transcript_activity(
    transcript,
    duration_seconds = duration_seconds
  )
  if (nrow(activity) == 0 || !requireNamespace("plotly", quietly = TRUE)) {
    return(NULL)
  }

  activity <- activity %>%
    dplyr::mutate(
      time_label = dashboard_individual_video_format_timecode(.data$minute_start),
      chat_tooltip = paste0(
        "Time: ", .data$time_label,
        "<br>Chat messages: ", scales::number(.data$chat_messages_per_minute, accuracy = 0.1),
        " per minute"
      ),
      dialogue_tooltip = paste0(
        "Time: ", .data$time_label,
        "<br>Streamer dialogue: ", scales::number(
          .data$streamer_dialogue_seconds_per_minute,
          accuracy = 0.1
        ),
        " seconds in this minute"
      )
    )

  tick_values <- unique(c(0, pretty(range(activity$minute_start), n = 4)))
  tick_values <- tick_values[
    is.finite(tick_values) &
      tick_values >= min(activity$minute_start) &
      tick_values <= max(activity$minute_start)
  ]
  chat_max <- max(activity$chat_messages_per_minute, na.rm = TRUE)
  chat_axis_max <- if (is.finite(chat_max) && chat_max > 0) {
    chat_max * 1.1
  } else {
    1
  }
  dialogue_axis_max <- 60 * 1.1

  plot <- plotly::plot_ly(
    activity,
    x = ~minute_start,
    source = "transcript_activity"
  )
  plot <- plotly::add_trace(
    plot,
    y = ~chat_messages_per_minute,
    type = "scatter",
    mode = "lines+markers",
    name = "Chat messages / minute",
    line = list(color = sun_data_brand_colors()[["orange"]], width = 2),
    marker = list(color = sun_data_brand_colors()[["orange"]], size = 5),
    text = ~chat_tooltip,
    hovertemplate = "%{text}<extra></extra>",
    yaxis = "y"
  )
  plot <- plotly::add_trace(
    plot,
    y = ~streamer_dialogue_seconds_per_minute,
    type = "scatter",
    mode = "lines+markers",
    name = "Streamer dialogue coverage",
    line = list(color = sun_data_brand_colors()[["blue"]], width = 2),
    marker = list(color = sun_data_brand_colors()[["blue"]], size = 5),
    text = ~dialogue_tooltip,
    hovertemplate = "%{text}<extra></extra>",
    yaxis = "y2"
  )
  plot <- plotly::layout(
    plot,
    xaxis = list(
      title = "Video time",
      tickmode = "array",
      tickvals = tick_values,
      ticktext = dashboard_individual_video_format_timecode(tick_values),
      automargin = TRUE
    ),
    yaxis = list(
      title = "Chat / min",
      range = c(0, chat_axis_max),
      automargin = TRUE
    ),
    yaxis2 = list(
      title = "Dialogue (sec/min)",
      overlaying = "y",
      side = "right",
      range = c(0, dialogue_axis_max),
      automargin = TRUE
    ),
    legend = list(orientation = "h", x = 0, y = 1.12),
    margin = list(l = 44, r = 44, b = 48, t = 55),
    hovermode = "x unified"
  )
  plotly::config(plot, responsive = TRUE, displaylogo = FALSE)
}

dashboard_individual_video_transcript_target_row <- function(transcript, seconds) {
  if (is.null(transcript) || nrow(transcript) == 0 ||
      !"seconds" %in% names(transcript)) {
    return(NA_integer_)
  }

  seconds <- if (length(seconds) > 0) {
    suppressWarnings(as.numeric(seconds[[1]]))
  } else {
    NA_real_
  }
  timestamps <- suppressWarnings(as.numeric(transcript$seconds))
  valid <- which(is.finite(timestamps) & timestamps >= 0)
  if (!is.finite(seconds) || length(valid) == 0) {
    return(NA_integer_)
  }

  later <- valid[timestamps[valid] >= seconds]
  if (length(later) > 0) later[[1]] else valid[[length(valid)]]
}

dashboard_individual_video_value_box <- function(title, value, note = NULL) {
  displayed_value <- if (is.null(note)) {
    value
  } else {
    htmltools::tagList(
      htmltools::tags$span(value),
      htmltools::tags$small(
        style = "display:block; margin-top:0.25rem; font-size:0.72rem; font-weight:400;",
        note
      )
    )
  }
  if (requireNamespace("bslib", quietly = TRUE)) {
    return(bslib::value_box(title = title, value = displayed_value))
  }
  htmltools::div(
    class = "dashboard-metric-card",
    htmltools::tags$div(class = "dashboard-metric-label", title),
    htmltools::tags$div(class = "dashboard-metric-value", displayed_value)
  )
}

dashboard_individual_video_metric_definition <- function(metric) {
  info <- dashboard_individual_video_metric_info(metric)
  snapshot_note <- if (identical(info$metric_kind[[1]], "cumulative")) {
    "The chart uses the cumulative value recorded at each daily snapshot."
  } else {
    "The chart uses the average or rate recorded at each daily snapshot."
  }

  htmltools::div(
    class = "plot-builder-definition",
    htmltools::div(class = "plot-builder-definition-label", "Definition"),
    htmltools::tags$p(info$definition[[1]]),
    htmltools::tags$p(
      class = "plot-builder-definition-note",
      snapshot_note
    )
  )
}

dashboard_individual_video_statistics_panel <- function(history, metrics) {
  statistics <- dashboard_individual_video_descriptive_statistics(
    history,
    metrics
  )
  if (nrow(statistics$variables) == 0) {
    return(NULL)
  }

  statistic_item <- function(label, value) {
    htmltools::div(
      class = "plot-builder-stat-item",
      htmltools::div(class = "plot-builder-stat-label", label),
      htmltools::div(class = "plot-builder-stat-value", value)
    )
  }

  variable_sections <- lapply(seq_len(nrow(statistics$variables)), function(index) {
    row <- statistics$variables[index, , drop = FALSE]
    format <- row$format[[1]]
    htmltools::div(
      class = "plot-builder-stat-section",
      htmltools::tags$h6(row$label[[1]]),
      htmltools::div(
        class = "plot-builder-stat-grid",
        statistic_item("Observations", scales::comma(row$observations[[1]])),
        statistic_item(
          "Minimum",
          dashboard_individual_video_format_value(row$minimum, format)
        ),
        statistic_item(
          "Mean",
          dashboard_individual_video_format_value(row$mean, format)
        ),
        statistic_item(
          "Median",
          dashboard_individual_video_format_value(row$median, format)
        ),
        statistic_item(
          "Maximum",
          dashboard_individual_video_format_value(row$maximum, format)
        ),
        statistic_item(
          "Standard deviation",
          dashboard_individual_video_format_value(row$standard_deviation, format)
        )
      )
    )
  })

  correlation_value <- if (is.finite(statistics$pearson_correlation)) {
    scales::number(statistics$pearson_correlation, accuracy = 0.001)
  } else {
    "N/A"
  }
  htmltools::div(
    class = "plot-builder-statistics",
    htmltools::tags$p(
      class = "plot-builder-stat-note",
      "Across snapshots in the selected date window"
    ),
    variable_sections,
    htmltools::div(
      class = "plot-builder-relationship",
      htmltools::tags$h6("Paired relationship"),
      htmltools::div(
        class = "plot-builder-stat-grid",
        statistic_item(
          "Paired snapshots",
          scales::comma(statistics$paired_observations)
        ),
        statistic_item("Pearson correlation", correlation_value)
      )
    )
  )
}

dashboard_individual_video_trend_plot <- function(history, metric) {
  dashboard_snapshot_chart(history, metric, change = FALSE)
}

dashboard_individual_video_change_plot <- function(history, metric) {
  dashboard_snapshot_chart(history, metric, change = TRUE)
}

dashboard_snapshot_chart <- function(history, metric, change) {
  series <- dashboard_individual_video_metric_series(history, metric)
  if (change && nrow(series)) series <- series[is.finite(series$change_per_day), ]
  if (!nrow(series)) return(NULL)
  info <- dashboard_individual_video_metric_info(metric)
  values <- if (change) series$change_per_day else series$value
  format_value <- function(x) {
    vapply(x, dashboard_individual_video_format_value, character(1), format = info$format[[1]])
  }
  detail <- if (change) {
    paste0("Days since prior snapshot: ", series$days_since_prior_snapshot,
           "<br>Total change: ", format_value(series$change),
           "<br>Average change/day: ", format_value(values))
  } else {
    paste0("Video age: ", series$video_age_days, " days<br>", info$label[[1]], ": ", format_value(values))
  }
  chart <- plotly::plot_ly(
    x = series$snapshot_date, y = values,
    text = paste0("Snapshot: ", series$snapshot_date, "<br>", detail),
    hoverinfo = "text"
  )
  colors <- sun_data_brand_colors()
  if (change) {
    chart <- plotly::add_bars(chart, marker = list(color = colors[["orange"]]))
  } else {
    chart <- plotly::add_trace(chart, type = "scatter", mode = "lines+markers",
                               line = list(color = colors[["blue"]]))
  }
  axis <- dashboard_individual_video_axis_config(info, if (change) c(0, values) else values)
  axis$nticks <- 5
  if (change) {
    axis$title <- paste(info$label[[1]], "per day (change)")
    axis$zeroline <- TRUE
  } else if (info$format[[1]] == "number" && all(values == round(values))) {
    axis$tickformat <- ",d"
    if (diff(axis$range) <= 6) axis$dtick <- 1
  }
  dates <- list(title = "Snapshot date", type = "date", automargin = TRUE, nticks = 4)
  if (nrow(series) <= 4) {
    dates$tickmode <- "array"
    dates$tickvals <- series$snapshot_date
    dates$ticktext <- format(series$snapshot_date, "%b %d")
  }
  chart <- plotly::layout(chart, xaxis = dates, yaxis = axis, showlegend = FALSE,
                          margin = list(l = 50, r = 18, b = 46, t = 28))
  plotly::config(chart, responsive = TRUE, displaylogo = FALSE)
}

dashboard_individual_video_axis_range <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) {
    return(c(0, 1))
  }
  limits <- range(x)
  span <- diff(limits)
  padding <- if (span > 0) span * 0.08 else max(abs(limits[[1]]) * 0.08, 1)
  c(limits[[1]] - padding, limits[[2]] + padding)
}

dashboard_individual_video_axis_config <- function(metric_info, values) {
  config <- list(
    title = metric_info$axis_label[[1]],
    range = dashboard_individual_video_axis_range(values),
    automargin = TRUE,
    zeroline = FALSE
  )
  format <- metric_info$format[[1]]
  if (identical(format, "currency")) {
    config$tickprefix <- "$"
    config$tickformat <- ",.2f"
  } else if (identical(format, "percent")) {
    config$ticksuffix <- "%"
    config$tickformat <- ",.1f"
  } else if (identical(format, "duration")) {
    config$ticksuffix <- " sec"
    config$tickformat <- ",.1f"
  } else {
    config$tickformat <- ",.1f"
    if (all(is.finite(values)) && all(values == round(values)) && diff(config$range) <= 6) {
      config$dtick <- 1
      config$tickformat <- ",d"
    }
  }
  config
}

dashboard_individual_video_scatter_plot <- function(
  history,
  x_metric,
  y_metric
) {
  x_info <- dashboard_individual_video_metric_info(x_metric)
  y_info <- dashboard_individual_video_metric_info(y_metric)
  if (is.null(history) || nrow(history) == 0 ||
      !all(c(x_metric, y_metric) %in% names(history))) {
    return(NULL)
  }

  x_label_value <- function(x) {
    vapply(
      x,
      dashboard_individual_video_format_value,
      character(1),
      format = x_info$format[[1]]
    )
  }
  y_label_value <- function(x) {
    vapply(
      x,
      dashboard_individual_video_format_value,
      character(1),
      format = y_info$format[[1]]
    )
  }

  plot_df <- history %>%
    dplyr::transmute(
      snapshot_date = as.Date(.data$snapshot_date),
      snapshot_label = format(.data$snapshot_date, "%Y-%m-%d"),
      video_age_days = .data$video_age_days,
      x_value = suppressWarnings(as.numeric(.data[[x_metric]])),
      y_value = suppressWarnings(as.numeric(.data[[y_metric]]))
    ) %>%
    dplyr::filter(
      !is.na(.data$snapshot_date),
      is.finite(.data$x_value),
      is.finite(.data$y_value)
    ) %>%
    dplyr::arrange(.data$snapshot_date) %>%
    dplyr::mutate(
      tooltip_text = paste0(
        "Snapshot: ", .data$snapshot_label,
        "<br>Video age: ", scales::comma(.data$video_age_days), " days",
        "<br>", x_info$label[[1]], ": ", x_label_value(.data$x_value),
        "<br>", y_info$label[[1]], ": ", y_label_value(.data$y_value)
      )
    )

  if (nrow(plot_df) == 0) {
    return(NULL)
  }

  plot <- plotly::plot_ly()
  plot <- plotly::add_trace(
    plot,
    data = plot_df,
    x = ~x_value,
    y = ~y_value,
    type = "scatter",
    mode = "lines+markers",
    line = list(color = sun_data_brand_colors()[["steel"]], width = 1.5),
    marker = list(color = sun_data_brand_colors()[["steel"]], size = 6),
    opacity = 0.42,
    hoverinfo = "skip",
    name = "Snapshot path",
    inherit = FALSE
  )
  plot <- plotly::add_trace(
    plot,
    data = plot_df,
    x = ~x_value,
    y = ~y_value,
    frame = ~snapshot_label,
    type = "scatter",
    mode = "markers",
    marker = list(
      color = sun_data_brand_colors()[["orange"]],
      size = 15,
      line = list(color = sun_data_brand_colors()[["midnight"]], width = 1.5)
    ),
    text = ~tooltip_text,
    hoverinfo = "text",
    name = "Selected snapshot",
    inherit = FALSE
  )
  plot <- plotly::layout(
    plot,
    xaxis = dashboard_individual_video_axis_config(x_info, plot_df$x_value),
    yaxis = dashboard_individual_video_axis_config(y_info, plot_df$y_value),
    margin = list(l = 48, r = 18, b = 95, t = 45),
    showlegend = FALSE,
    hovermode = "closest"
  )
  plot <- plotly::animation_opts(
    plot,
    frame = 550,
    transition = 250,
    redraw = FALSE
  )
  plot <- plotly::animation_slider(
    plot,
    pad = list(t = 55, l = 4, r = 4),
    currentvalue = list(prefix = "Snapshot: ", xanchor = "left", font = list(size = 12, color = "#34495e"))
  )
  plot <- plotly::animation_button(
    plot,
    x = 1,
    xanchor = "right",
    y = 1,
    yanchor = "bottom",
    pad = list(t = 0, r = 0)
  )
  plotly::config(plot, responsive = TRUE, displaylogo = FALSE)
}
