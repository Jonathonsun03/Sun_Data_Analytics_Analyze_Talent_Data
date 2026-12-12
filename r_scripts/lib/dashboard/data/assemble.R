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

  prepared <- dashboard_prepare_snapshot(dashboard_files, title_classifications, talent_folder)
  analytics <- prepared$analytics
  monetary <- prepared$monetary
  demo <- prepared$demo
  geo <- geo_history
  content_types <- dashboard_canonical_content_types(content_types)
  content <- dashboard_video_content(analytics, monetary, talent_folder, content_types)
  on_stage("Analyzing publishing patterns")
  summaries <- dashboard_content_results(analytics, monetary, content, reference_day, min_topic_n)
  weekday_summary <- summaries$weekday_summary
  topic_weekday_summary <- summaries$topic_weekday_summary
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
  on_stage("Preparing content and audience summaries")
  out <- list(
    overview = dashboard_build_overview(analytics, monetary, demo, talent_folder, data_source, data_root),
    lifecycle = lifecycle,
    audience_summary = dashboard_try(audience_age_gender_trends_prep(demo_df = demo, freq = "month"), NULL),
    audience_geography = dashboard_try(dashboard_build_audience_geography(geo), NULL),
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
  out <- c(out, dashboard_overview_results(analytics, monetary, top_n_videos), summaries)
  out$recommendations$story <- dashboard_build_recommendations(out)
  out
}
