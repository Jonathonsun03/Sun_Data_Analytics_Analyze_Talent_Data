# Creator overview summary.

dashboard_metric_value <- function(dashboard_data, metric) {
  analytics <- dashboard_data$source_data$analytics
  monetary <- dashboard_data$source_data$monetary

  switch(
    metric,
    total_views = sum(suppressWarnings(as.numeric(analytics$views)), na.rm = TRUE),
    total_revenue = if (!is.null(monetary) && "Estimated Revenue" %in% names(monetary)) {
      sum(suppressWarnings(as.numeric(monetary$`Estimated Revenue`)), na.rm = TRUE)
    } else {
      NA_real_
    },
    video_count = if (!is.null(analytics) && "Video ID" %in% names(analytics)) {
      dplyr::n_distinct(analytics$`Video ID`)
    } else {
      nrow(analytics)
    },
    average_views = mean(suppressWarnings(as.numeric(analytics$views)), na.rm = TRUE),
    stop("Unsupported dashboard metric: ", metric, call. = FALSE)
  )
}

dashboard_metric_display <- function(dashboard_data, metric) {
  value <- dashboard_metric_value(dashboard_data, metric)
  switch(
    metric,
    total_revenue = if (is.na(value)) "N/A" else scales::dollar(value, accuracy = 1),
    average_views = if (is.nan(value) || is.na(value)) "N/A" else scales::comma(round(value)),
    if (is.na(value)) "N/A" else scales::comma(round(value))
  )
}

dashboard_overview_metrics <- c(
  total_views = "Total Views",
  total_revenue = "Total Revenue",
  video_count = "Videos / Streams",
  average_views = "Average Views"
)

dashboard_overview_summary <- function(talent, period, value) {
  tags <- htmltools::tags
  rows <- lapply(names(dashboard_overview_metrics), function(metric) {
    label <- dashboard_overview_metrics[[metric]]
    tags$tr(
      class = "dashboard-presentation-container",
      `data-title` = label,
      tags$th(
        scope = "row",
        class = "dashboard-presentation-container__header",
        tags$span(label)
      ),
      tags$td(class = "dashboard-presentation-container__body", tags$span(value(metric)))
    )
  })
  tags$div(
    class = "creator-summary",
    tags$div(class = "creator-context", tags$strong(talent), tags$span(period)),
    tags$table(`aria-label` = "Creator performance summary", tags$tbody(rows))
  )
}

dashboard_overview_outputs <- function(output, data) {
  lapply(names(dashboard_overview_metrics), function(metric) {
    output[[paste0("overview_", metric)]] <- shiny::renderText({
      dashboard_metric_display(data(), metric)
    })
  })
  invisible(NULL)
}
