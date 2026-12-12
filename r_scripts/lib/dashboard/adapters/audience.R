# Audience plot and geography-map adapters.

dashboard_audience_plot <- function(dashboard_data, talent) {
  if (is.null(dashboard_data$audience_summary) || nrow(dashboard_data$audience_summary) == 0) {
    return(dashboard_empty_state("Audience age and gender data are unavailable for this selection."))
  }
  plot <- audience_age_gender_trends_plot(
    plot_df = dashboard_data$audience_summary,
    talent = talent
  )
  # Keep the monthly observations, but limit labels in the three stacked panels.
  dates <- dashboard_data$audience_summary$.period
  months <- as.numeric(diff(range(dates, na.rm = TRUE))) / 30.44
  date_scale <- plot$scales$get_scales("x")
  date_scale$breaks <- scales::breaks_width(paste(max(1, ceiling(months / 10)), "months"))
  share_scale <- plot$scales$get_scales("y")
  share_scale$breaks <- scales::breaks_extended(n = 3)

  plot <- dashboard_card_ggplot(plot) +
    ggplot2::labs(x = NULL) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(angle = 0),
      legend.position = "right"
    )
  plotly::layout(
    dashboard_ggplotly(plot, compact = TRUE),
    margin = list(t = 32, b = 74, l = 76, r = 12)
  )
}

dashboard_audience_geography_map <- function(dashboard_data, talent = NULL) {
  audience_geography_plotly(
    dashboard_data$audience_geography,
    talent = talent,
    empty_state = dashboard_empty_state
  )
}
