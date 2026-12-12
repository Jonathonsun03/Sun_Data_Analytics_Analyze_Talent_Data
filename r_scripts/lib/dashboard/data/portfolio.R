# Aggregate video snapshots in DuckDB before returning talent histories to Shiny.

dash_data_portfolio_history <- function(
  database_path,
  access,
  talent_codes,
  dates,
  content_type = "all",
  content_only = FALSE
) {
  talent_codes <- unique(as.character(talent_codes))
  if (!isTRUE(access$authorized) || !length(talent_codes) ||
      !all(vapply(talent_codes, dashboard_talent_is_authorized, logical(1), access))) {
    stop("Select only talents authorized for this session.", call. = FALSE)
  }
  if (length(content_type) != 1 || !content_type %in% c("all", "live", "video", "short")) {
    stop("Select a supported content type.", call. = FALSE)
  }
  if (length(dates) != 2 || anyNA(dates) || dates[[1]] > dates[[2]]) {
    stop("Select a valid snapshot date range.", call. = FALSE)
  }

  con <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = dashboard_resolve_database_path(database_path),
    read_only = TRUE
  )
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  placeholders <- paste(rep("?", length(talent_codes)), collapse = ", ")
  params <- c(as.list(talent_codes), as.list(as.Date(dates)))
  content_sql <- if (content_type == "all") "" else "AND lower(v.content_type) = ?"
  if (nzchar(content_sql)) {
    params <- c(params, list(content_type))
  }

  if (content_only) {
    rows <- DBI::dbGetQuery(
      con, dash_data_portfolio_content_sql(placeholders, content_sql), params = params
    )
    if (nrow(rows)) rows <- dashboard_company_parse_classifications(rows)
    return(rows)
  }

  history <- DBI::dbGetQuery(con, dash_data_portfolio_sql(placeholders, content_sql), params = params)
  releases <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT v.talent_code, CAST(v.published_at AS DATE) AS published",
      "FROM catalog.videos v JOIN catalog.talents t USING (talent_code)",
      paste0("WHERE t.active AND v.talent_code IN (", placeholders, ")"),
      "AND CAST(v.published_at AS DATE) BETWEEN CAST(? AS DATE) - 27 AND ?", content_sql
    ),
    params = params
  )
  list(
    history = dash_metric_portfolio_releases(history, releases),
    published = sum(releases$published >= dates[[1]])
  )
}

dash_data_portfolio_sql <- function(placeholders, content_sql) {
  paste(
    "SELECT a.talent_code, a.snapshot_date,",
    "  CAST(COUNT(DISTINCT a.video_id) AS DOUBLE) AS video_count,",
    "  SUM(CAST(a.views AS DOUBLE)) AS views,",
    "  CAST(COUNT(a.views) AS DOUBLE) AS measured,",
    "  SUM(m.estimated_revenue) AS revenue,",
    "  1000 * SUM(m.estimated_revenue) FILTER (WHERE a.views IS NOT NULL)",
    "    / NULLIF(SUM(a.views) FILTER (WHERE m.estimated_revenue IS NOT NULL), 0) AS rpm,",
    "  SUM(a.average_view_duration * CAST(a.views AS DOUBLE)) FILTER (WHERE a.views > 0)",
    "    / NULLIF(SUM(a.views) FILTER (WHERE a.average_view_duration IS NOT NULL AND a.views > 0), 0)",
    "    AS duration,",
    "  AVG(a.views) AS mean_views, MEDIAN(a.views) AS median_views,",
    "  SUM(CAST(a.estimated_minutes_watched AS DOUBLE)) / 60 AS watch_hours,",
    "  SUM(CAST(a.subscribers_gained AS DOUBLE)) AS subscribers_gained,",
    "  SUM(CAST(a.subscribers_gained AS DOUBLE) - a.subscribers_lost) AS net_subscribers,",
    "  SUM(a.average_view_percentage * CAST(a.views AS DOUBLE)) FILTER (WHERE a.views > 0)",
    "    / NULLIF(SUM(CAST(a.views AS DOUBLE)) FILTER (",
    "        WHERE a.average_view_percentage IS NOT NULL AND a.views > 0), 0)",
    "    AS average_view_percentage",
    "FROM clean.video_analytics_snapshots AS a",
    "LEFT JOIN clean.video_monetary_snapshots m USING (talent_code, channel_id, video_id, snapshot_date)",
    "JOIN catalog.talents AS t ON a.talent_code = t.talent_code AND t.active",
    "JOIN catalog.videos AS v ON v.video_id = a.video_id",
    "  AND v.channel_id = a.channel_id AND v.talent_code = a.talent_code",
    paste0("WHERE a.talent_code IN (", placeholders, ")"),
    "AND a.snapshot_date BETWEEN ? AND ?",
    content_sql,
    "GROUP BY a.talent_code, a.snapshot_date",
    "ORDER BY a.talent_code, a.snapshot_date"
  )
}

dash_data_portfolio_content_sql <- function(placeholders, content_sql) {
  paste(
    "WITH latest AS (",
    " SELECT a.talent_code, a.channel_id, a.video_id, a.views, a.average_view_percentage,",
    "   v.content_type, strftime(v.published_at, '%A') AS weekday",
    " FROM clean.video_analytics_snapshots a",
    " JOIN catalog.videos v USING (talent_code, channel_id, video_id)",
    " JOIN catalog.talents t ON t.talent_code = a.talent_code AND t.active",
    paste0(" WHERE a.talent_code IN (", placeholders, ")"),
    " AND a.snapshot_date BETWEEN ? AND ?", content_sql,
    " QUALIFY a.snapshot_date = MAX(a.snapshot_date) OVER (PARTITION BY a.talent_code)",
    "), classified AS (",
    " SELECT l.*, r.classification_json,",
    "   CASE WHEN r.collaborative_energy THEN 'Collaboration'",
    "        WHEN NOT r.collaborative_energy THEN 'Solo' END AS collaboration",
    " FROM latest l LEFT JOIN classification.title_classification_results r",
    " USING (talent_code, channel_id, video_id)",
    " QUALIFY ROW_NUMBER() OVER (PARTITION BY l.talent_code, l.video_id",
    "   ORDER BY r.created_at DESC NULLS LAST, r.confidence DESC NULLS LAST) = 1",
    ") SELECT talent_code, video_id, content_type, weekday, classification_json, collaboration,",
    " CAST(COUNT(*) AS DOUBLE) AS videos, SUM(CAST(views AS DOUBLE)) AS views,",
    " CAST(COUNT(views) AS DOUBLE) AS measured,",
    " SUM(average_view_percentage * CAST(views AS DOUBLE)) AS weighted,",
    " CAST(SUM(views) FILTER (WHERE average_view_percentage IS NOT NULL) AS DOUBLE) AS weight",
    " FROM classified GROUP BY ALL"
  )
}
