suppressPackageStartupMessages({
  library(dplyr)
})

source("r_scripts/lib/duckdb/db_connect.R")
source("r_scripts/lib/dashboard/data/engagement.R")
source("r_scripts/lib/dashboard/data/portfolio.R")
source("r_scripts/lib/dashboard/metrics/portfolio.R")
source(file.path("r_scripts", "lib", "dashboard", "data", "sources.R"))
source(file.path("r_scripts", "lib", "dashboard", "data", "mart.R"))
source(file.path("r_scripts", "lib", "dashboard", "data", "snapshot_queries.R"))
source(file.path("r_scripts", "lib", "plots", "report", "bundle_A", "00_Bundle_A_Helpers.R"))
source(file.path("r_scripts", "lib", "dashboard", "data", "filters.R"))

assert_equal <- function(x, y, message) {
  if (!identical(x, y)) {
    stop(message, call. = FALSE)
  }
}

snapshots <- tibble::tibble(
  `Video ID` = rep(c("video-1", "video-2"), each = 3),
  `Published At` = as.POSIXct(rep("2026-01-01", 6), tz = "UTC"),
  date = rep(as.Date(c("2026-08-15", "2026-08-16", "2026-08-17")), 2),
  views = c(10, 15, 21, 20, 24, 30)
)

windowed <- dashboard_apply_snapshot_window(
  snapshots,
  start_date = "2026-08-16",
  end_date = "2026-08-17"
)
assert_equal(
  sort(unique(windowed$date)),
  as.Date(c("2026-08-16", "2026-08-17")),
  "The dashboard window must use analytics snapshot dates."
)
assert_equal(
  nrow(windowed),
  4L,
  "The snapshot window should retain every video's daily rows."
)

latest <- dashboard_latest_snapshot_rows(windowed)
assert_equal(
  unique(latest$date),
  as.Date("2026-08-17"),
  "Cross-sectional metrics must use the latest selected snapshot."
)
assert_equal(
  sort(latest$`Video ID`),
  c("video-1", "video-2"),
  "The latest selected snapshot must retain every tracked video."
)

# No audience tables are present. Overview and lifecycle must not query them.
check_snapshot_queries <- function() {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  sql <- function(statement) DBI::dbExecute(con, statement)
  sql("CREATE SCHEMA catalog")
  sql("CREATE SCHEMA clean")
  sql("CREATE TABLE catalog.channels AS
       SELECT 'A' talent_code, 'c' channel_id, 'Creator' channel_name")
  sql("CREATE TABLE catalog.videos AS
       SELECT talent_code, channel_id, video_id, 'Title' title, DATE '2026-01-01' published_at,
              'video' content_type, 100 duration_seconds, 'PT100S' duration_iso
       FROM catalog.channels CROSS JOIN (VALUES ('v1'), ('v2')) v(video_id)")
  sql("CREATE TABLE clean.video_analytics_snapshots AS
       SELECT talent_code, channel_id, video_id, DATE '2026-01-01' + i::INT snapshot_date,
              i AS views, i estimated_minutes_watched, i average_view_duration,
              i average_view_percentage, i subscribers_gained, i subscribers_lost
       FROM catalog.videos CROSS JOIN range(7) t(i) WHERE video_id = 'v1' OR i < 3")
  sql("CREATE TABLE clean.video_monetary_snapshots AS
       SELECT *, views AS views_monetary_check, views estimated_revenue, 1 cpm
       FROM clean.video_analytics_snapshots WHERE views < 3")

  latest <- dashboard_snapshot_files(con, "A", "latest", "2026-01-02", "2026-01-05")
  assert_equal(latest$video_analytics$`Video ID`, "v1", "Do not carry stale videos forward.")
  assert_equal(latest$video_analytics$date, as.Date("2026-01-05"), "Use the historical end date.")
  assert_equal(nrow(latest$video_monetary), 2L, "Revenue has its own latest eligible date.")
  empty <- dashboard_snapshot_files(con, "A", "latest", "2026-01-06", NULL)
  assert_equal(nrow(empty$video_monetary), 0L, "Do not pull revenue from before the window.")

  day <- dashboard_snapshot_files(con, "A", "lifecycle", "2026-01-05", "2026-01-05")
  assert_equal(as.integer(day$video_analytics$views), c(0L, 3L, 4L, 6L), "Keep first, prior, selected and last.")
  assert_equal(day$observation_counts$observation_count, 7L, "Keep the complete observation count.")

  stopifnot(is.na(latest$video_analytics$engagedViews))
  sql("ALTER TABLE clean.video_analytics_snapshots ADD COLUMN engaged_views BIGINT")
  sql("UPDATE clean.video_analytics_snapshots SET engaged_views = 0 WHERE views = 4")
  updated <- dashboard_snapshot_files(con, "A", "latest", "2026-01-02", "2026-01-05")
  stopifnot(updated$video_analytics$engagedViews == 0)
  sql("CREATE TABLE catalog.talents AS SELECT 'A' talent_code, TRUE AS active")
  sql("UPDATE clean.video_analytics_snapshots SET engaged_views = 2 WHERE views = 1")
  sql("UPDATE clean.video_analytics_snapshots SET engaged_views = 3 WHERE views = 2 AND video_id = 'v1'")
  totals <- DBI::dbGetQuery(
    con,
    dash_data_portfolio_sql("?", "", con),
    params = list("A", as.Date("2026-01-01"), as.Date("2026-01-05"))
  )
  stopifnot(identical(totals$engaged_views, c(NA_real_, 4, NA_real_, NA_real_, 0)))
  stopifnot(all(is.na(totals$likes)))
  growth <- dash_metric_portfolio_growth(totals, "engaged_views")
  stopifnot(identical(growth$gain, c(0, -4)))
  stopifnot(all(dash_metric_portfolio_additive() %in% dash_metric_portfolio_definitions()$metric))

  sql("CREATE SCHEMA mart")
  sql("CREATE TABLE mart.input_versions AS SELECT 'A' talent_code, 'lifecycle' AS domain")
  sql("CREATE TABLE mart.video_lifecycle AS SELECT 1 AS id")
  sql("CREATE TABLE mart.pending AS SELECT * FROM mart.input_versions")
  stopifnot(!dashboard_mart_current(con, "A", "lifecycle"))
  sql("DELETE FROM mart.pending")
  stopifnot(dashboard_mart_current(con, "A", "lifecycle"))
  stopifnot(!dashboard_mart_current(con, "B", "lifecycle"))
}

check_snapshot_queries()
cat("dashboard snapshot filter tests passed\n")
