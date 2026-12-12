# Creator-dashboard data assembly.

build_creator_dashboard_data <- function(
  talent,
  data_source = c("unified_db", "datalake", "staging"),
  data_root = NULL,
  database_path = NULL,
  start_date = NULL,
  end_date = NULL,
  content_types = c("live", "video", "short"),
  reference_day = "Monday",
  min_topic_n = 3,
  top_n_videos = 20,
  include_lifecycle_reports = TRUE,
  on_stage = function(detail) invisible(NULL)
) {
  data_source <- match.arg(tolower(data_source), c("unified_db", "datalake", "staging"))
  if (identical(data_source, "unified_db")) {
    database_path <- dashboard_resolve_database_path(database_path)
    unified_data <- dashboard_load_unified_database(database_path, talent)
    data_root <- database_path
    talent_path <- NA_character_
    talent_folder <- unified_data$talent_name
    talent_files <- unified_data$talent_files
    title_classifications <- unified_data$title_classifications
  } else {
    data_root <- dashboard_resolve_data_root(data_source = data_source, data_root = data_root)
    talent_path <- select_talent(talent, root = data_root)
    talent_folder <- basename(talent_path)
    talent_files <- TalentFiles(talent_path)
    title_classifications <- load_title_classifications(talent = talent_folder)
  }

  on_stage("Preparing video snapshots")
  dashboard_files <- .normalize_talent_files(talent_files)
  analytics_history <- dashboard_apply_snapshot_window(
    .get_type_data(dashboard_files, "video_analytics"),
    start_date,
    end_date
  )
  if (nrow(analytics_history) == 0) {
    stop("No analytics snapshots are available in the selected date range.", call. = FALSE)
  }

  monetary_history <- dashboard_apply_snapshot_window(
    .get_type_data(dashboard_files, "video_monetary"),
    start_date,
    end_date
  )
  demo_history <- dashboard_apply_snapshot_window(
    .get_type_data(dashboard_files, "video_demographics"),
    start_date,
    end_date
  )
  geo_history <- dashboard_try(
    dashboard_apply_snapshot_window(
      .get_type_data(dashboard_files, "video_geography"),
      start_date,
      end_date
    ),
    NULL
  )

  # Cards, rankings, and recommendations use the latest snapshot inside the
  # selected window. The full histories remain available for longitudinal
  # plots so cumulative metrics are never summed repeatedly in cross-sections.
  dashboard_files$video_analytics <- dashboard_latest_snapshot_rows(analytics_history)
  dashboard_files$video_monetary <- dashboard_latest_snapshot_rows(monetary_history)
  dashboard_files$video_demographics <- dashboard_latest_snapshot_rows(demo_history)

  prepared <- video_preps_with_titles(
    files = dashboard_files,
    titles = title_classifications,
    talent = talent_folder,
    dedupe = TRUE,
    key_cols = "Video ID",
    sort_cols = c("confidence", "published_at", "Published At"),
    # Match Bundle A/B dashboard-facing imports: dedupe video-level analytics
    # and monetary rows, but preserve demographic segment rows for audience plots.
    dedupe_sets = c("analytics", "monetary"),
    prep_sets = c("analytics", "monetary", "demo"),
    title_sets = c("analytics", "monetary"),
    content_type_sets = c("analytics", "monetary")
  )

  analytics <- prepared$analytics
  monetary <- prepared$monetary
  demo <- prepared$demo
  geo <- geo_history

  content_types <- dashboard_canonical_content_types(content_types)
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

  content <- if ("Content Type" %in% names(stream_video_level)) {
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

  on_stage("Analyzing publishing patterns")
  weekday_summary <- dashboard_try(day_of_week_performance_prep(analytics, monetary), NULL)
  topic_weekday_summary <- purrr::map(
    content,
    ~ dashboard_try(
      dashboard_build_topic_weekday(.x, reference_day = reference_day, min_topic_n = min_topic_n),
      NULL
    )
  )
  on_stage("Calculating video performance over time")
  lifecycle <- dashboard_try(
    dashboard_build_lifecycle_data(
      talent_files = talent_files,
      title_classifications = title_classifications,
      talent_folder = talent_folder,
      start_date = start_date,
      end_date = end_date,
      content_types = content_types,
      include_reports = include_lifecycle_reports
    ),
    NULL
  )
  tag_column <- if (
    "canonical_tags" %in% names(analytics) &&
      "canonical_tags" %in% names(monetary)
  ) {
    "canonical_tags"
  } else {
    "tags"
  }

  on_stage("Preparing content and audience summaries")
  out <- list(
    overview = dashboard_build_overview(analytics, monetary, demo, talent_folder, data_source, data_root),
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
    topic_weekday_summary = topic_weekday_summary,
    lifecycle = lifecycle,
    audience_summary = dashboard_try(audience_age_gender_trends_prep(demo_df = demo, freq = "month"), NULL),
    audience_geography = dashboard_try(dashboard_build_audience_geography(geo), NULL),
    top_videos = dashboard_build_top_videos(analytics, monetary, top_n = top_n_videos),
    recommendations = list(
      weekday = if (is.null(weekday_summary) || nrow(weekday_summary) == 0) {
        NULL
      } else {
        rank_col <- if ("MedianViewsPerVideo" %in% names(weekday_summary)) {
          "MedianViewsPerVideo"
        } else if ("AverageViewsPerVideo" %in% names(weekday_summary)) {
          "AverageViewsPerVideo"
        } else {
          NULL
        }
        if (is.null(rank_col)) {
          weekday_summary
        } else {
        weekday_summary %>%
          dplyr::arrange(dplyr::desc(.data[[rank_col]]))
        }
      },
      topic_weekday = purrr::map(topic_weekday_summary, "recommendations"),
      lifecycle = if (is.null(lifecycle)) NULL else lifecycle$leaders
    ),
    source_data = list(
      talent_path = talent_path,
      analytics = analytics,
      analytics_history = analytics_history,
      monetary = monetary,
      monetary_history = monetary_history,
      demo = demo,
      geo = geo,
      content = content,
      title_classifications = title_classifications
    )
  )
  out$recommendations$story <- dashboard_build_recommendations(out)
  out
}
