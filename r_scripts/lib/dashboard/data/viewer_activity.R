# Community-dashboard data access and assembly.

dash_data_community_reader <- function(database_path, backend) {
  if (backend == "postgres") return(dash_data_postgres_reader())
  dashboard_connect_reader(dashboard_resolve_database_path(database_path))
}

dashboard_community_talent_catalog <- function(database_path = NULL, backend = c("duckdb", "postgres")) {
  backend <- match.arg(backend)
  con <- dash_data_community_reader(database_path, backend)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbGetQuery(
    con,
    paste(
      "WITH activity_bounds AS (",
      "  SELECT talent_code,",
      "    MIN(CAST(stream_at AS DATE)) AS earliest_chat_date,",
      "    MAX(CAST(stream_at AS DATE)) AS latest_chat_date,",
      "    COUNT(DISTINCT video_id) AS videos_with_chat",
      "  FROM analysis.viewer_video_activity",
      "  GROUP BY talent_code",
      ")",
      "SELECT talent.talent_code, talent.talent_name,",
      "  bounds.earliest_chat_date, bounds.latest_chat_date,",
      "  bounds.videos_with_chat",
      "FROM catalog.talents AS talent",
      "LEFT JOIN activity_bounds AS bounds USING (talent_code)",
      "WHERE talent.active",
      "ORDER BY talent.talent_name"
    )
  ) %>%
    dplyr::mutate(
      earliest_chat_date = as.Date(.data$earliest_chat_date),
      latest_chat_date = as.Date(.data$latest_chat_date),
      videos_with_chat = as.integer(.data$videos_with_chat)
    )
}

dashboard_load_community_data <- function(
  database_path,
  talent_code,
  start_date = NULL,
  end_date = NULL,
  minimum_messages = 1L,
  overlap_max_videos = 16L,
  backend = c("duckdb", "postgres"),
  defer_details = FALSE,
  video_id = NULL
) {
  backend <- match.arg(backend)
  con <- dash_data_community_reader(database_path, backend)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  activity <- dashboard_stage("community.activity", load_viewer_video_activity(
    con,
    talent_code = talent_code,
    start_date = start_date,
    end_date = end_date,
    minimum_messages = minimum_messages,
    video_id = video_id
  ))
  available_videos <- dashboard_stage("community.streams", load_available_live_videos(
    con,
    talent_code = talent_code,
    start_date = start_date,
    end_date = end_date,
    video_id = video_id
  ))

  if (!is.null(video_id)) {
    available_videos <- available_videos[available_videos$video_id %in% video_id, ]
    activity <- activity[activity$video_id %in% available_videos$video_id, ]
  }

  if (nrow(activity) == 0L) {
    return(list(
      activity = activity,
      available_videos = available_videos,
      explorer = NULL,
      community_shape = NULL,
      layer_attendance = NULL,
      layer_tags = NULL,
      summary = list(
        chatters = 0L,
        available_live_videos = nrow(available_videos),
        videos_with_chat = 0L,
        messages = 0
      )
    ))
  }

  community_shape <- dashboard_stage("community.prepare", viewer_activity_community_shape_prep(
    activity,
    max_overlap_videos = overlap_max_videos
  ))
  result <- list(
    activity = activity,
    available_videos = available_videos,
    community_shape = community_shape,
    summary = list(
      chatters = nrow(community_shape$profiles),
      available_live_videos = nrow(available_videos),
      videos_with_chat = dplyr::n_distinct(activity$video_id),
      messages = sum(activity$message_count)
    )
  )
  if (defer_details) return(result)
  labels <- dashboard_community_labels(con, talent_code, available_videos)
  result$explorer <- viewer_activity_video_explorer_prep(activity, available_videos, labels)
  result$layer_attendance <- dashboard_community_layer_attendance(
    activity, community_shape$profiles, labels$filter_topics
  )
  result$layer_tags <- labels$filter_keywords
  result
}

dashboard_community_labels <- function(con, talent_code, available_videos) {
  classifications <- load_title_classification_contributions(con, talent_code)
  scoped_video_ids <- unique(available_videos$video_id)
  classifications[c("topics", "keywords", "filter_topics", "filter_keywords")] <- lapply(
    classifications[c("topics", "keywords", "filter_topics", "filter_keywords")],
    function(rows) {
      if (is.null(rows) || nrow(rows) == 0L) return(rows)
      dplyr::filter(rows, .data$video_id %in% scoped_video_ids)
    }
  )

  classifications
}

dashboard_community_details <- function(data, scope, database, backend) {
  labels <- shiny::reactive({
    current <- data()
    shiny::req(nrow(current$activity) > 0L)
    con <- dash_data_community_reader(database, backend)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    dashboard_community_labels(con, scope()$talent_code, current$available_videos)
  })
  list(
    explorer = shiny::reactive({
      current <- data()
      viewer_activity_video_explorer_prep(current$activity, current$available_videos, labels())
    }),
    attendance = shiny::reactive({
      current <- data()
      dashboard_community_layer_attendance(
        current$activity, current$community_shape$profiles, labels()$filter_topics
      )
    }),
    tags = shiny::reactive(labels()$filter_keywords)
  )
}
