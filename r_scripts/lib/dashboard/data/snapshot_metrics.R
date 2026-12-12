# Shared snapshot metrics for interactive and standalone dashboards.
dashboard_prepare_snapshot <- function(dashboard_files, title_classifications, talent_folder) {
  sets <- c("analytics", "monetary")
  if (!is.null(dashboard_files$video_demographics)) sets <- c(sets, "demo")
  video_preps_with_titles(
    files = dashboard_files,
    titles = title_classifications,
    talent = talent_folder,
    dedupe = TRUE,
    key_cols = "Video ID",
    sort_cols = c("confidence", "published_at", "Published At"),
    # Match Bundle A/B dashboard-facing imports: dedupe video-level analytics
    # and monetary rows, but preserve demographic segment rows for audience plots.
    dedupe_sets = c("analytics", "monetary"),
    prep_sets = sets,
    title_sets = c("analytics", "monetary"),
    content_type_sets = c("analytics", "monetary")
  )
}

dashboard_video_content <- function(analytics, monetary, talent_folder, content_types) {
  stream_video_level <- analytics
  if (!is.null(monetary) && nrow(monetary) > 0 && "Video ID" %in% names(stream_video_level)) {
    stream_video_level <- stream_video_level %>%
      dplyr::select(-dplyr::any_of(c("Estimated Revenue", "CPM"))) %>%
      dplyr::left_join(
        monetary %>% dplyr::select(dplyr::all_of("Video ID"), dplyr::any_of(c("Estimated Revenue", "CPM"))),
        by = "Video ID"
      )
  }
  stream_video_level <- stream_video_level %>% dplyr::mutate(talent_name = talent_folder)

  if ("Content Type" %in% names(stream_video_level)) {
    available <- sort(unique(tolower(trimws(as.character(stream_video_level$`Content Type`)))))
    keep_types <- intersect(content_types, available)
    purrr::map(
      keep_types,
      ~ stream_video_level %>%
        dplyr::filter(tolower(trimws(as.character(.data$`Content Type`))) == .x)
    ) %>%
      rlang::set_names(keep_types)
  } else {
    list()
  }
}

dashboard_overview_results <- function(analytics, monetary, top_n_videos) {
  list(
    monthly_performance = dashboard_try(
      performance_trends_over_time_prep(analytics, monetary, freq = "month"),
      NULL
    ),
    content_summary = list(
      total_views = dashboard_try(total_views_content_type_prep(analytics), NULL),
      average_views = dashboard_try(average_views_content_type_prep(analytics), NULL),
      engagement = dashboard_try(
        engagement_summary_content_type_prep(
          analytics %>% dplyr::mutate(avg_view_prop = .data$averageViewPercentage / 100),
          metric_col = "avg_view_prop"
        ),
        NULL
      )
    ),
    top_videos = dashboard_build_top_videos(analytics, monetary, top_n = top_n_videos)
  )
}

dashboard_content_results <- function(analytics, monetary, content, reference_day, min_topic_n) {
  weekday_summary <- dashboard_try(day_of_week_performance_prep(analytics, monetary), NULL)
  topic_weekday_summary <- purrr::map(
    content,
    ~ dashboard_try(
      dashboard_build_topic_weekday(.x, reference_day = reference_day, min_topic_n = min_topic_n),
      NULL
    )
  )
  tag_column <- if (
    "canonical_tags" %in% names(analytics) &&
      "canonical_tags" %in% names(monetary)
  ) {
    "canonical_tags"
  } else {
    "tags"
  }

  list(
    content_strategy = list(
      collab_summary = dashboard_try(
        collaboration_effectiveness_prep(analytics, monetary),
        NULL
      ),
      topic_summary = dashboard_try(
        topic_performance_prep(analytics, monetary, top_n = 8),
        NULL
      ),
      tag_summary = dashboard_try(
        tag_performance_prep(
          analytics,
          monetary,
          tags_col = tag_column,
          top_n = 15,
          min_videos = 2
        ),
        NULL
      )
    ),
    weekday_summary = weekday_summary,
    weekend_weekday_distribution = dashboard_try(
      weekend_vs_weekday_distribution_prep(analytics, monetary),
      NULL
    ),
    topic_weekday_summary = topic_weekday_summary
  )
}
