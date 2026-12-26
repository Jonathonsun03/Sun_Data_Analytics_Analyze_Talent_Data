# Version 3 of the ingestion lakehouse. Never read a partially refreshed domain.
dashboard_mart_current <- function(con, talent_code, domain) {
  target <- switch(domain, geography = "geography_daily", lifecycle = "video_lifecycle")
  available <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT COUNT(*) = 3 AS ready FROM information_schema.tables",
      "WHERE table_schema = 'mart' AND table_name IN ('input_versions', 'pending', ?)"
    ),
    params = list(target)
  )
  if (!isTRUE(available$ready[[1]])) return(FALSE)
  result <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT EXISTS (SELECT 1 FROM mart.input_versions WHERE talent_code = ? AND domain = ?)",
      "AND NOT EXISTS (SELECT 1 FROM mart.pending WHERE talent_code = ? AND domain = ?) AS ready"
    ),
    params = list(talent_code, domain, talent_code, domain)
  )
  isTRUE(result$ready[[1]])
}

dashboard_mart_geography <- function(read) {
  read(
    paste(
      'SELECT snapshot_date AS date, country_code AS Country, estimated_views AS "Est Views (calc)"',
      "FROM mart.geography_daily WHERE talent_code = ?"
    ),
    "ORDER BY snapshot_date, country_code"
  )
}

dashboard_mart_lifecycle <- function(read) {
  observations <- read(
    paste(
      'SELECT video_id AS "Video ID", snapshot_date, video_age_days, views_cumulative,',
      "revenue_cumulative, full_first_observed_date, full_last_observed_date,",
      "full_num_observations, full_first_observed_views, full_first_observed_revenue,",
      "full_first_observed_age_days FROM mart.video_lifecycle WHERE talent_code = ?"
    ),
    "ORDER BY video_id, snapshot_date"
  )
  # Metadata may change between ingestions. Resolve current titles and content
  # types once for each video present in the window, including older uploads.
  metadata <- read(
    dashboard_analytics_sql(),
    "QUALIFY ROW_NUMBER() OVER (PARTITION BY a.video_id ORDER BY a.snapshot_date DESC) = 1"
  )
  list(video_analytics = metadata, lifecycle_daily = observations)
}

dashboard_mart_panel <- function(files, titles, talent) {
  metadata <- bundle_e_prepare_analytics(files$video_analytics, titles, talent)
  columns <- c(
    "Video ID", "Title", "Channel Name", "Channel ID", "publish_date", "Published At",
    "Content Type", "content_type", "topic", "tags", "primary_reference",
    "collab_group", "collaborative_energy"
  )
  tibble::as_tibble(files$lifecycle_daily) %>%
    dplyr::left_join(dplyr::select(metadata, dplyr::any_of(columns)), by = "Video ID") %>%
    dplyr::mutate(
      full_observed_span_days = as.integer(.data$full_last_observed_date - .data$full_first_observed_date)
    ) %>%
    bundle_e_capture_flags()
}

dashboard_geography_rows <- function(con, read, talent_code) {
  postgres <- inherits(con, "PqConnection")
  if (!postgres && dashboard_mart_current(con, talent_code, "geography")) {
    return(dashboard_mart_geography(read))
  }
  source <- paste(
    "FROM clean.video_geography AS g",
    "JOIN catalog.channels AS c USING (channel_id, talent_code)",
    "WHERE g.talent_code = ?"
  )
  if (postgres) {
    # The reader appends the applied bounds before the grouping clause.
    return(read(
      paste(
        'SELECT g.snapshot_date AS date, UPPER(TRIM(g.country)) AS "Country",',
        'SUM(g.estimated_views) AS "Est Views (calc)"', source,
        "AND g.estimated_views IS NOT NULL"
      ),
      "GROUP BY 1, 2 ORDER BY 1, 2"
    ))
  }
  read(
    paste('SELECT g.snapshot_date AS date, g.country AS "Country",',
          'g.estimated_views AS "Est Views (calc)"', source),
    "ORDER BY g.snapshot_date, g.video_id, g.country"
  )
}
