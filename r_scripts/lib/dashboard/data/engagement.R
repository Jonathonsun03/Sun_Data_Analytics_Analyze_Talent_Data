# Shared report names, database projections and dashboard labels.
dashboard_engagement_fields <- function() {
  c(
    likes = "likes", dislikes = "dislikes", shares = "shares",
    videos_added_to_playlists = "videosAddedToPlaylists",
    videos_removed_from_playlists = "videosRemovedFromPlaylists",
    engaged_views = "engagedViews"
  )
}

dashboard_engagement_definitions <- function() {
  tibble::tribble(
    ~metric, ~label, ~format, ~definition,
    "likes", "Likes", "number",
    "Positive ratings recorded for the videos.",
    "dislikes", "Dislikes", "number",
    "Negative ratings recorded for the videos.",
    "shares", "Shares", "number",
    "Times viewers used the YouTube Share button.",
    "videos_added_to_playlists", "Playlist additions", "number",
    "Times viewers added the videos to playlists.",
    "videos_removed_from_playlists", "Playlist removals", "number",
    "Times viewers removed the videos from playlists.",
    "engaged_views", "Engaged views", "number",
    "Views counted by YouTube as engaged views. For Shorts, viewers stayed beyond the opening seconds."
  )
}

# During deployment an older reader database may still lack all six columns.
dashboard_engagement_sql <- function(con, aggregate = FALSE, api_names = FALSE) {
  fields <- dashboard_engagement_fields()
  available <- if (!is.null(con)) {
    names(DBI::dbGetQuery(con, "SELECT * FROM clean.video_analytics_snapshots LIMIT 0"))
  }
  projections <- vapply(names(fields), function(field) {
    value <- if (field %in% available) paste0("a.", field) else "CAST(NULL AS BIGINT)"
    if (aggregate) {
      value <- sprintf(
        "CASE WHEN COUNT(%s) = COUNT(*) THEN SUM(CAST(%s AS DOUBLE PRECISION)) END",
        value, value
      )
    }
    alias <- if (api_names) fields[[field]] else field
    sprintf('%s AS "%s",', value, alias)
  }, character(1))
  paste(projections, collapse = " ")
}
