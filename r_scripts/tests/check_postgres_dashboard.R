# Read-only smoke check after dashboard publication, from the repository root.
source("r_scripts/lib/dashboard/load.R")
duckdb_connect <- function(...) stop("Unexpected DuckDB connection in PostgreSQL mode")

check_postgres_dashboard <- function() {
  db <- dashboard_client_database("postgres")
  con <- dash_data_postgres_reader()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  catalog <- dashboard_unified_talent_catalog(db)
  eligible <- catalog[!is.na(catalog$latest_analytics_snapshot_date), ]
  stopifnot(nrow(eligible) > 0L)
  selected <- which.min(eligible$latest_analytics_video_count)
  code <- eligible$talent_code[[selected]]
  end <- eligible$latest_analytics_snapshot_date[[selected]]
  dates <- c(end - 6, end)
  creator <- dashboard_creator_overview(db, code, dates[1], end, "postgres")
  stopifnot(nrow(creator$source_data$analytics) > 0L)
  dashboard_creator_files(creator$selection, "lifecycle")
  dashboard_creator_files(creator$selection, "audience")
  dashboard_load_company_analytics(db, code, dates[1], end)
  access <- list(authorized = TRUE, allowed_talent_codes = code)
  for (content in c(FALSE, TRUE)) {
    dash_data_portfolio_history(db, access, code, dates, content_only = content)
  }
  videos <- dashboard_individual_video_catalog(db, code)
  history <- dashboard_load_individual_video_history(db, code, videos$video_id[1])
  stopifnot(nrow(history) > 0L)
  for (attempt in 1:2) {
    catalog_reader <- dashboard_video_reader(db, "video_catalog")
    history_reader <- dashboard_video_reader(db, "video_history")
    stopifnot(
      identical(catalog_reader(access, code), videos),
      identical(history_reader(access, code, videos$video_id[1]), history)
    )
  }
  track <- DBI::dbGetQuery(
    con,
    "SELECT talent_code, video_id FROM text.subtitle_sentence_units LIMIT 1"
  )
  transcript <- dashboard_load_individual_video_transcript(db, track$talent_code, track$video_id)
  stopifnot(identical(attr(transcript, "subtitle_status"), "cleaned"))
  community <- dashboard_community_talent_catalog(db, "postgres")
  chat <- community[which(community$videos_with_chat > 0), ]
  stopifnot(nrow(chat) > 0)
  active <- which.min(chat$videos_with_chat)
  day <- chat$latest_chat_date[active]
  result <- dashboard_load_community_data(db, chat$talent_code[active], day, day, backend = "postgres")
  stopifnot(nrow(result$activity) > 0)
  overview <- dashboard_load_community_data(
    db, chat$talent_code[active], day, day, backend = "postgres", defer_details = TRUE
  )
  if (nrow(overview$available_videos)) {
    video <- overview$available_videos$video_id[1]
    stream <- dashboard_load_community_data(
      db, chat$talent_code[active], day, day, backend = "postgres",
      defer_details = TRUE, video_id = video
    )
    rows <- overview$activity[overview$activity$video_id == video, ]
    rownames(rows) <- NULL
    stopifnot(identical(rows, stream$activity))
  }
  scope <- function() list(talent_code = chat$talent_code[active])
  details <- dashboard_community_details(function() overview, scope, db, "postgres")
  shiny::isolate({
    stopifnot(
      is.null(overview$explorer),
      identical(overview$summary, result$summary),
      identical(details$explorer(), result$explorer),
      identical(details$attendance(), result$layer_attendance),
      identical(details$tags(), result$layer_tags)
    )
  })
  message("Five dashboard read paths and deferred community results passed with DuckDB disabled.")
}
check_postgres_dashboard()
