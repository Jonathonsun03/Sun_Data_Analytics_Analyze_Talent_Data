# Comparison definitions and summaries shared by the portfolio pages.

dash_metric_portfolio_definitions <- function() {
  existing <- tibble::tribble(
    ~metric, ~label, ~format, ~definition,
    "revenue", "Estimated revenue", "currency",
    "Recorded estimated revenue across tracked videos, in dollars.",
    "rpm", "Revenue per 1,000 views", "currency",
    "Estimated revenue per thousand views for videos with both measures.",
    "duration", "Average view duration", "duration",
    "Playback duration in seconds, weighted by views.",
    "frequency", "Releases per 28 days", "number",
    "Videos published in the 28 days ending on each snapshot date.",
    "views", "Total views", "number",
    "Sum of recorded views across tracked videos at each snapshot.",
    "mean_views", "Average views per video", "number",
    "Mean views across tracked videos with recorded views at each snapshot.",
    "median_views", "Median views per video", "number",
    "Median views across tracked videos with recorded views at each snapshot.",
    "watch_hours", "Watch hours", "number",
    "Sum of recorded minutes watched across tracked videos, converted to hours.",
    "subscribers_gained", "Video-page subscriptions", "number",
    "Recorded subscription events attributed to the tracked videos’ watch pages.",
    "net_subscribers", "Net video-page subscriptions", "number",
    "Subscriptions gained minus subscriptions lost, summed over videos with both measures.",
    "average_view_percentage", "Views-weighted average view %", "percent",
    "Average view percentages weighted by video views, using videos with a recorded percentage and positive views.",
    "video_count", "Tracked videos", "number",
    "Number of distinct videos represented in the snapshot for the selected content type."
  )
  dplyr::bind_rows(existing, dashboard_engagement_definitions())
}

dash_metric_portfolio_additive <- function() {
  c(
    "views", "revenue", "watch_hours", "subscribers_gained", "net_subscribers", "video_count",
    names(dashboard_engagement_fields())
  )
}

dash_metric_portfolio_pairs <- function(history, x_metric, y_metric) {
  history %>%
    dplyr::mutate(x_value = .data[[x_metric]], y_value = .data[[y_metric]]) %>%
    dplyr::filter(is.finite(.data$x_value), is.finite(.data$y_value))
}

dash_metric_portfolio_statistics <- function(pairs, by_talent) {
  grouped <- if (by_talent) {
    dplyr::group_by(pairs, Group = .data$talent)
  } else {
    dplyr::group_by(pairs, Group = "Selected talents")
  }
  grouped %>%
    dplyr::summarise(
      Pairs = dplyr::n(),
      `Mean X` = mean(.data$x_value),
      `Mean Y` = mean(.data$y_value),
      `Median X` = stats::median(.data$x_value),
      `Median Y` = stats::median(.data$y_value),
      `Pearson r` = if (dplyr::n() >= 3 &&
        dplyr::n_distinct(.data$x_value) > 1 && dplyr::n_distinct(.data$y_value) > 1) {
        stats::cor(.data$x_value, .data$y_value)
      } else {
        NA_real_
      },
      .groups = "drop"
    )
}

dash_metric_portfolio_releases <- function(history, releases) {
  history$frequency <- numeric(nrow(history))
  for (code in unique(history$talent_code)) {
    published <- sort(as.numeric(releases$published[releases$talent_code == code]))
    rows <- history$talent_code == code
    days <- as.numeric(history$snapshot_date[rows])
    history$frequency[rows] <- findInterval(days, published) - findInterval(days - 28, published)
  }
  history
}

dash_metric_portfolio_growth <- function(history, metric) {
  # Older snapshots predate engagement collection. Start at the first measurement.
  if (metric %in% names(dashboard_engagement_fields())) {
    history <- dplyr::filter(history, is.finite(.data[[metric]]))
  }
  history %>%
    dplyr::arrange(.data$snapshot_date) %>%
    dplyr::group_by(.data$talent_code) %>%
    dplyr::mutate(
      value = .data[[metric]],
      start = dplyr::first(.data$snapshot_date),
      baseline = dplyr::first(.data$value),
      elapsed = as.numeric(.data$snapshot_date - .data$start),
      gain = if (dplyr::n() > 1) .data$value - .data$baseline else NA_real_,
      growth = 100 * .data$gain / dplyr::if_else(.data$baseline > 0, .data$baseline, NA_real_),
      indexed = 100 + .data$growth,
      daily = .data$gain / dplyr::na_if(.data$elapsed, 0)
    ) %>%
    dplyr::ungroup()
}

dash_metric_portfolio_total <- function(x) {
  if (any(is.finite(x))) sum(x[is.finite(x)]) else NA_real_
}

dash_metric_portfolio_content <- function(content, dimension) {
  content %>%
    dplyr::group_by(Talent = .data$talent, Category = dplyr::coalesce(.data[[dimension]], "Unknown")) %>%
    dplyr::summarise(
      Videos = sum(.data$videos),
      Views = dash_metric_portfolio_total(.data$views),
      `Average views` = .data$Views / sum(.data$measured),
      `Retention %` = dash_metric_portfolio_total(.data$weighted) /
        dplyr::na_if(sum(.data$weight, na.rm = TRUE), 0),
      .groups = "drop"
    ) %>%
    dplyr::mutate(`Mix %` = 100 * .data$Videos / sum(.data$Videos), .by = "Talent") %>%
    dplyr::arrange(dplyr::desc(.data$Views))
}

dash_metric_portfolio_comparison <- function(history, metric, talents) {
  series <- dash_metric_portfolio_growth(history, metric)
  last <- series %>%
    dplyr::slice_max(.data$snapshot_date, by = talent_code, with_ties = FALSE)
  total <- dash_metric_portfolio_total(last$gain)
  last$share <- 100 * last$gain / dplyr::na_if(total, 0)
  dplyr::left_join(talents, dplyr::select(last, -talent), by = "talent_code")
}

dash_metric_portfolio_trend <- function(history, metric, combined) {
  if (!combined) return(dplyr::mutate(history, y_value = .data[[metric]]))
  count <- dplyr::n_distinct(history$talent_code)
  history %>%
    dplyr::group_by(.data$snapshot_date) %>%
    dplyr::filter(sum(is.finite(.data[[metric]])) == count) %>%
    dplyr::summarise(talent = "Portfolio", y_value = sum(.data[[metric]]), .groups = "drop")
}
