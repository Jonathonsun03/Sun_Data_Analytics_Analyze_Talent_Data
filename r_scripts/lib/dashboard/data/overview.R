# A separate, small file keeps chart payloads off the Overview path.
dashboard_overview_valid <- function(data, key) {
  !is.null(key) && identical(dashboard_creator_key(data$selection), key) &&
    is.data.frame(data$overview) && is.data.frame(data$source_data$analytics) &&
    nrow(data$source_data$analytics) > 0L &&
    all(c("monetary", "title_classifications", "latest_analytics") %in% names(data$source_data)) &&
    all(c("monthly_performance", "content_summary", "top_videos") %in% names(data))
}

dashboard_overview_read <- function(selection, directory = dashboard_creator_directory()) {
  key <- dashboard_creator_key(selection)
  dashboard_read_overview(key, directory, ".overview.rds", dashboard_overview_valid)
}

dashboard_read_overview <- function(key, directory, suffix, validate) {
  if (is.null(key)) return(NULL)
  tryCatch({
    path <- file.path(directory, paste0(key$code, suffix))
    if (!file.exists(path) || !dashboard_creator_private(directory)) return(NULL)
    saved <- readRDS(path)
    if (identical(saved$format, 1L) && identical(saved$key, key) &&
        validate(saved$data, key)) return(saved$data)
    NULL
  }, error = function(e) NULL)
}

dashboard_community_directory <- function() {
  file.path(dirname(dashboard_creator_directory()), "community-overview")
}

dashboard_community_key <- function(scope, revision) {
  if (!is.null(scope$video) || !identical(scope$minimum_messages, 1L)) return(NULL)
  dashboard_creator_key(list(
    backend = "postgres", talent = scope$talent_code, revision = revision,
    start_date = scope$start_date, end_date = scope$end_date
  ))
}

dashboard_community_valid <- function(data, key) {
  !is.null(key) && is.data.frame(data$activity) && is.data.frame(data$available_videos) &&
    nrow(data$activity) > 0L && is.data.frame(data$community_shape$profiles) &&
    identical(unique(data$activity$talent_code), key$code) &&
    isTRUE(all(data$available_videos$talent_code == key$code)) &&
    identical(data$summary$chatters, nrow(data$community_shape$profiles))
}

dashboard_community_read <- function(scope, revision, directory = dashboard_community_directory()) {
  if (Sys.getenv("SDA_COMMUNITY_PRECOMPUTE") != "1") return(NULL)
  key <- dashboard_community_key(scope, revision)
  dashboard_read_overview(key, directory, ".rds", dashboard_community_valid)
}
