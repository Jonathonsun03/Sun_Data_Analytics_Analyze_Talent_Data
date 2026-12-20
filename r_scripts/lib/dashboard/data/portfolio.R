# Aggregate video snapshots in the database before returning talent histories to Shiny.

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

  con <- dashboard_connect_reader(dashboard_resolve_database_path(database_path))
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  placeholders <- paste(rep("?", length(talent_codes)), collapse = ", ")
  params <- c(as.list(talent_codes), as.list(as.Date(dates)))
  content_sql <- if (content_type == "all") "" else "AND lower(v.content_type) = ?"
  if (nzchar(content_sql)) {
    params <- c(params, list(content_type))
  }

  if (content_only) {
    rows <- lakehouse_bound_query(
      con, dash_data_portfolio_content_sql(placeholders, content_sql, inherits(con, "PqConnection")), params = params
    )
    if (nrow(rows)) rows <- dashboard_company_parse_classifications(rows)
    return(rows)
  }

  history <- lakehouse_bound_query(con, dash_data_portfolio_sql(placeholders, content_sql, con), params = params)
  releases <- lakehouse_bound_query(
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

dash_data_portfolio_sql <- function(placeholders, content_sql, con = NULL) {
  paste(
    "SELECT a.talent_code, a.snapshot_date,",
    "  CAST(COUNT(DISTINCT a.video_id) AS DOUBLE PRECISION) AS video_count,",
    "  SUM(CAST(a.views AS DOUBLE PRECISION)) AS views,",
    "  CAST(COUNT(a.views) AS DOUBLE PRECISION) AS measured,",
    dashboard_engagement_sql(con, aggregate = TRUE),
    "  SUM(m.estimated_revenue) AS revenue,",
    "  1000 * SUM(m.estimated_revenue) FILTER (WHERE a.views IS NOT NULL)",
    "    / NULLIF(SUM(a.views) FILTER (WHERE m.estimated_revenue IS NOT NULL), 0) AS rpm,",
    "  SUM(a.average_view_duration * CAST(a.views AS DOUBLE PRECISION)) FILTER (WHERE a.views > 0)",
    "    / NULLIF(SUM(a.views) FILTER (WHERE a.average_view_duration IS NOT NULL AND a.views > 0), 0)",
    "    AS duration,",
    "  AVG(a.views) AS mean_views, PERCENTILE_CONT(0.5) WITHIN GROUP (ORDER BY a.views) AS median_views,",
    "  SUM(CAST(a.estimated_minutes_watched AS DOUBLE PRECISION)) / 60 AS watch_hours,",
    "  SUM(CAST(a.subscribers_gained AS DOUBLE PRECISION)) AS subscribers_gained,",
    "  SUM(CAST(a.subscribers_gained AS DOUBLE PRECISION) - a.subscribers_lost) AS net_subscribers,",
    "  SUM(a.average_view_percentage * CAST(a.views AS DOUBLE PRECISION)) FILTER (WHERE a.views > 0)",
    "    / NULLIF(SUM(CAST(a.views AS DOUBLE PRECISION)) FILTER (",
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

dash_data_portfolio_content_sql <- function(placeholders, content_sql, postgres = FALSE) {
  weekday <- if (postgres) "to_char(v.published_at, 'FMDay')" else "strftime(v.published_at, '%A')"
  paste(
    "WITH eligible AS (",
    " SELECT a.talent_code, a.channel_id, a.video_id, a.views, a.average_view_percentage,",
    "   v.content_type,", weekday, "AS weekday, a.snapshot_date,",
    "   MAX(a.snapshot_date) OVER (PARTITION BY a.talent_code) AS latest_day",
    " FROM clean.video_analytics_snapshots a",
    " JOIN catalog.videos v USING (talent_code, channel_id, video_id)",
    " JOIN catalog.talents t ON t.talent_code = a.talent_code AND t.active",
    paste0(" WHERE a.talent_code IN (", placeholders, ")"),
    " AND a.snapshot_date BETWEEN ? AND ?", content_sql,
    " ), latest AS (SELECT * FROM eligible WHERE snapshot_date = latest_day",
    "), classified AS (",
    " SELECT l.*, r.classification_json,",
    "   CASE WHEN r.collaborative_energy THEN 'Collaboration'",
    "        WHEN NOT r.collaborative_energy THEN 'Solo' END AS collaboration,",
    " ROW_NUMBER() OVER (PARTITION BY l.talent_code, l.video_id",
    "   ORDER BY r.created_at DESC NULLS LAST, r.confidence DESC NULLS LAST) AS rn",
    " FROM latest l LEFT JOIN classification.title_classification_results r",
    " USING (talent_code, channel_id, video_id)",
    ") SELECT talent_code, video_id, content_type, weekday, classification_json, collaboration,",
    " CAST(COUNT(*) AS DOUBLE PRECISION) AS videos, SUM(CAST(views AS DOUBLE PRECISION)) AS views,",
    " CAST(COUNT(views) AS DOUBLE PRECISION) AS measured,",
    " SUM(average_view_percentage * CAST(views AS DOUBLE PRECISION)) AS weighted,",
    " CAST(SUM(views) FILTER (WHERE average_view_percentage IS NOT NULL) AS DOUBLE PRECISION) AS weight",
    " FROM classified WHERE rn = 1 GROUP BY talent_code, video_id, content_type, weekday, classification_json, collaboration"
  )
}
