# SQL projections are shared with the full standalone report. Only the
# interactive paths restrict dates and omit unused sources.
dashboard_snapshot_files <- function(con, talent_code, scope, start_date, end_date) {
  scope <- match.arg(scope, c("full", "latest", "audience", "lifecycle"))
  start <- dashboard_parse_optional_date(start_date, "start_date")
  end <- dashboard_parse_optional_date(end_date, "end_date")
  if (!is.na(start) && !is.na(end) && start > end) {
    stop("`start_date` cannot be after `end_date`.", call. = FALSE)
  }

  read <- function(query, order_by, latest = FALSE) {
    params <- list(talent_code)
    if (scope != "full") {
      if (!is.na(start)) {
        query <- paste(query, "AND snapshot_date >= ?")
        params <- c(params, list(start))
      }
      if (!is.na(end)) {
        query <- paste(query, "AND snapshot_date <= ?")
        params <- c(params, list(end))
      }
      # One date across the eligible joined rows, independently per source.
      if (latest && inherits(con, "PqConnection")) {
        order_by <- if (identical(order_by, demographic_order)) {
          'ORDER BY "Video ID", "Viewer Age", "Viewer Gender"'
        } else {
          'ORDER BY "Video ID"'
        }
        query <- paste(
          "WITH eligible AS (", query, ") SELECT * FROM eligible",
          "WHERE date = (SELECT MAX(date) FROM eligible)"
        )
      } else if (latest) {
        query <- paste(query, "QUALIFY snapshot_date = MAX(snapshot_date) OVER ()")
      }
    }
    if (inherits(con, "PqConnection")) {
      order_by <- gsub('("Video ID"|[agdm]\\.video_id)', '\\1 COLLATE "C"', order_by)
    }
    lakehouse_bound_query(con, paste(query, order_by), params = params)
  }

  demographic_order <- "ORDER BY d.snapshot_date, d.video_id, d.viewer_age, d.viewer_gender"
  if (scope == "audience") {
    use_mart <- !inherits(con, "PqConnection") && dashboard_mart_current(con, talent_code, "geography")
    return(list(
      video_demographics = read(dashboard_demographics_sql(), demographic_order, latest = TRUE),
      video_geography = if (use_mart) dashboard_mart_geography(read) else read(
        paste(
          'SELECT g.snapshot_date AS date, g.country AS "Country", g.estimated_views AS "Est Views (calc)"',
          "FROM clean.video_geography AS g",
          "JOIN catalog.channels AS c USING (channel_id, talent_code)",
          "WHERE g.talent_code = ?"
        ),
        "ORDER BY g.snapshot_date, g.video_id, g.country"
      )
    ))
  }
  if (scope == "lifecycle") {
    if (!inherits(con, "PqConnection") && dashboard_mart_current(con, talent_code, "lifecycle")) {
      return(dashboard_mart_lifecycle(read))
    }
    return(dashboard_lifecycle_files(con, talent_code, start, end))
  }
  files <- list(
    video_analytics = read(dashboard_analytics_sql(con), "ORDER BY a.snapshot_date, a.video_id", latest = TRUE),
    video_monetary = read(dashboard_monetary_sql(), "ORDER BY m.snapshot_date, m.video_id", latest = TRUE)
  )
  if (scope == "full") {
    files$video_demographics <- read(dashboard_demographics_sql(), demographic_order)
    files$video_geography <- read(dashboard_geography_sql(), "ORDER BY g.snapshot_date, g.video_id, g.country")
  }
  files
}

dashboard_analytics_sql <- function(con = NULL) {
  paste(
    "SELECT",
    "  a.video_id AS \"Video ID\",",
    "  a.channel_id AS \"Channel ID\",",
    "  c.channel_name AS \"Channel Name\",",
    "  v.title AS \"Title\",",
    "  v.published_at AS \"Published At\",",
    "  a.snapshot_date AS date,",
    "  v.content_type AS \"Content Type\",",
    "  a.views,",
    if (!is.null(con)) dashboard_engagement_sql(con, api_names = TRUE) else "",
    "  a.estimated_minutes_watched AS \"estimatedMinutesWatched\",",
    "  a.average_view_duration AS \"averageViewDuration\",",
    "  a.average_view_percentage AS \"averageViewPercentage\",",
    "  a.subscribers_gained AS \"subscribersGained\",",
    "  a.subscribers_lost AS \"subscribersLost\",",
    "  v.duration_seconds AS \"DurationSeconds\",",
    "  v.duration_iso AS \"DurationISO\"",
    "FROM clean.video_analytics_snapshots AS a",
    "JOIN catalog.videos AS v USING (video_id, channel_id, talent_code)",
    "JOIN catalog.channels AS c USING (channel_id, talent_code)",
    "WHERE a.talent_code = ?"
  )
}

dashboard_monetary_sql <- function() {
  paste(
    "SELECT",
    "  m.video_id AS \"Video ID\",",
    "  m.channel_id AS \"Channel ID\",",
    "  c.channel_name AS \"Channel Name\",",
    "  v.title AS \"Title\",",
    "  v.published_at AS \"Published At\",",
    "  m.snapshot_date AS date,",
    "  v.content_type AS \"Content Type\",",
    "  m.views_monetary_check,",
    "  m.estimated_revenue AS \"Estimated Revenue\",",
    "  m.cpm AS \"CPM\",",
    "  v.duration_seconds AS \"DurationSeconds\",",
    "  v.duration_iso AS \"DurationISO\"",
    "FROM clean.video_monetary_snapshots AS m",
    "JOIN catalog.videos AS v USING (video_id, channel_id, talent_code)",
    "JOIN catalog.channels AS c USING (channel_id, talent_code)",
    "WHERE m.talent_code = ?"
  )
}

dashboard_demographics_sql <- function() {
  paste(
    "SELECT",
    "  d.video_id AS \"Video ID\",",
    "  d.channel_id AS \"Channel ID\",",
    "  c.channel_name AS \"Channel Name\",",
    "  d.snapshot_date AS date,",
    "  d.viewer_age AS \"Viewer Age\",",
    "  d.viewer_gender AS \"Viewer Gender\",",
    "  d.viewer_percentage AS \"Viewer Percentage\"",
    "FROM clean.video_demographics AS d",
    "JOIN catalog.channels AS c USING (channel_id, talent_code)",
    "WHERE d.talent_code = ?"
  )
}

dashboard_geography_sql <- function() {
  paste(
    "SELECT",
    "  g.video_id AS \"Video ID\",",
    "  g.channel_id AS \"Channel ID\",",
    "  c.channel_name AS \"Channel Name\",",
    "  g.snapshot_date AS date,",
    "  g.country AS \"Country\",",
    "  g.viewer_percentage AS \"Viewer Percentage\",",
    "  g.estimated_views AS \"Est Views (calc)\",",
    "  g.estimated_minutes_watched AS \"estimatedMinutesWatched\"",
    "FROM clean.video_geography AS g",
    "JOIN catalog.channels AS c USING (channel_id, talent_code)",
    "WHERE g.talent_code = ?"
  )
}

# Retain the observations required for full-history metadata and the delta
# at the left edge, even when the user selects just a single historical day.
dashboard_lifecycle_files <- function(con, talent_code, start, end) {
  bounds <- paste(
    "WITH observations AS (", dashboard_analytics_sql(con), "),",
    "limits AS (SELECT COALESCE(?::DATE, '-infinity'::DATE) AS lo,",
    "COALESCE(?::DATE, 'infinity'::DATE) AS hi),",
    'bounds AS (SELECT "Video ID", MIN(date) AS first_day, MAX(date) AS last_day,',
    "MAX(date) FILTER (WHERE date < lo) AS prior_day,",
    "COUNT(DISTINCT date)::INTEGER AS observation_count",
    'FROM observations CROSS JOIN limits GROUP BY "Video ID"',
    "HAVING BOOL_OR(date BETWEEN lo AND hi))"
  )
  read <- function(query, money = FALSE) {
    params <- list(talent_code, start, end)
    if (money) params <- c(params, list(talent_code))
    lakehouse_bound_query(
      con,
      paste(
        bounds, 'SELECT s.*, b.observation_count FROM', query, 'AS s',
        'JOIN bounds AS b USING ("Video ID") CROSS JOIN limits',
        "WHERE s.date BETWEEN lo AND hi OR s.date IN (first_day, last_day, prior_day)",
        'ORDER BY s.date, s."Video ID"', if (inherits(con, "PqConnection")) 'COLLATE "C"' else ""
      ),
      params = params
    )
  }
  analytics <- read("observations")
  monetary <- read(paste("(", dashboard_monetary_sql(), ")"), money = TRUE)
  counts <- unique(analytics[c("Video ID", "observation_count")])
  analytics$observation_count <- NULL
  monetary$observation_count <- NULL
  list(video_analytics = analytics, video_monetary = monetary, observation_counts = counts)
}
