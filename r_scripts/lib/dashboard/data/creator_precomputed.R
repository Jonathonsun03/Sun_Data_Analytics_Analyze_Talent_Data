# The PostgreSQL reader's private socket directory is shared by the analytics
# and Creator hosts. Only the nightly analytics account publishes here.
dashboard_creator_directory <- function() {
  socket <- Sys.getenv("SDA_DASHBOARD_PG_SOCKET")
  if (!nzchar(socket) || socket == "/var/run/postgresql") {
    socket <- file.path(dirname(get_datalake_root()), "Processed", "pg-client")
  }
  file.path(socket, "creator-tabs")
}

dashboard_creator_private <- function(directory) {
  info <- file.info(directory)
  isTRUE(info$isdir) && bitwAnd(info$mode, as.octmode("077")) == 0L
}

dashboard_creator_key <- function(selection) {
  code <- selection$talent
  revision <- selection$revision
  if (!identical(selection$backend, "postgres") || is.null(revision) ||
      length(code) != 1L || is.na(code) ||
      !any(revision$source_name == "publication") ||
      any(revision$source_name == paste0("paused:", code)) ||
      !grepl("^[A-Za-z][A-Za-z0-9_-]{0,79}$", code)) return(NULL)
  dates <- c(selection$start_date, selection$end_date)
  if (length(dates) != 2L || anyNA(dates)) return(NULL)
  version <- if ("audience:tracking" %in% revision$source_name) 2L else 1L
  list(version = version, code = code, dates = as.Date(dates), revision = revision)
}

dashboard_creator_valid <- function(bundle, key) {
  is.list(bundle) && !is.null(key) && identical(bundle$key, key) &&
    is.data.frame(bundle$lifecycle$video_summary) && nrow(bundle$lifecycle$video_summary) > 0 &&
    all(c("live", "video", "short") %in% names(bundle$lifecycle$type_curves)) &&
    is.list(bundle$content$content_strategy) &&
    all(c("weekday_summary", "weekend_weekday_distribution", "topic_weekday_summary") %in%
          names(bundle$content)) &&
    (if (key$version == 1L) is.null(bundle$audience) else dashboard_audience_valid(bundle$audience)) &&
    is.list(bundle$charts)
}

dashboard_creator_read <- function(selection, directory = dashboard_creator_directory()) {
  key <- dashboard_creator_key(selection)
  if (is.null(key)) return(NULL)
  tryCatch({
    path <- file.path(directory, paste0(key$code, ".rds"))
    if (!file.exists(path) || !dashboard_creator_private(directory)) return(NULL)
    bundle <- readRDS(path)
    if (!dashboard_creator_valid(bundle, key)) return(NULL)
    if (!identical(bundle$plotly_version, as.character(utils::packageVersion("plotly")))) {
      bundle$charts <- list()
      if (!is.null(bundle$audience)) bundle$audience$charts <- list()
    }
    bundle
  }, error = function(e) {
    message("Creator precomputation unavailable for ", key$code, ". Using live data.")
    NULL
  })
}

# Save built traces and layout, never a widget's captured data functions,
# session, dependencies or machine-specific library paths.
dashboard_creator_chart_payload <- function(widget) {
  if (!inherits(widget, "plotly")) return(NULL)
  built <- plotly::plotly_build(widget)
  fields <- setdiff(names(built$x), c("visdat", "cur_data", "attrs"))
  payload <- built$x[fields]
  restored <- plotly::plotly_build(dashboard_creator_widget(payload))
  if (!identical(built$x$data, restored$x$data) ||
      !identical(built$x$frames, restored$x$frames) ||
      !identical(built$x$layout, restored$x$layout)) return(NULL)
  payload
}

dashboard_creator_widget <- function(payload) {
  widget <- plotly::plot_ly()
  widget$x <- payload
  widget
}

dashboard_creator_chart <- function(data, chart) {
  payload <- data$precomputed_charts[[chart]]
  if (!is.null(payload)) return(dashboard_creator_widget(payload))
  label <- data$overview$value[data$overview$metric == "Talent"][[1]]
  switch(
    chart,
    age = dashboard_lifecycle_latest_views_age_plot(data, label),
    momentum = dashboard_lifecycle_recent_vs_lifetime_plot(data, label),
    short =, live =, video = dashboard_lifecycle_type_age_curve_plot(data, label, chart),
    longevity = dashboard_lifecycle_topic_longevity_plot(data, label),
    topics = dashboard_topic_performance_plot(data, label),
    tags = dashboard_tag_performance_plot(data, label),
    collaboration = dashboard_collaboration_performance_compact_plot(data),
    stop("Unknown Creator chart")
  )
}
