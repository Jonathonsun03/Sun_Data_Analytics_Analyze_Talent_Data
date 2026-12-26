# One applied selection per Shiny session. Deferred reads never consult draft inputs.
dashboard_creator_overview <- function(
  database_path, talent, start_date, end_date, backend = c("duckdb", "postgres")
) {
  backend <- match.arg(backend)
  selected <- dashboard_load_unified_database(database_path, talent, "latest", start_date, end_date, backend)
  files <- selected$talent_files
  titles <- selected$title_classifications
  name <- selected$talent_name
  prepared <- dashboard_prepare_snapshot(files, titles, name)
  analytics <- prepared$analytics
  monetary <- prepared$monetary
  data <- dashboard_overview_results(analytics, monetary, top_n_videos = 20)
  data$overview <- dashboard_build_overview(analytics, monetary, NULL, name, "unified_db", database_path)
  data$source_data <- list(
    analytics = analytics,
    monetary = monetary,
    title_classifications = titles,
    latest_analytics = files$video_analytics
  )
  data$selection <- list(
    database_path = database_path,
    backend = backend,
    revision = selected$revision,
    talent = selected$talent_code,
    name = name,
    start_date = start_date,
    end_date = end_date
  )
  data
}

dashboard_creator_files <- function(selection, scope) {
  if (identical(selection$backend, "postgres")) {
    return(dash_data_postgres_snapshots(
      selection$talent, scope, selection$start_date, selection$end_date
    ))
  }
  con <- dashboard_connect_reader(selection$database_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  active <- dashboard_select_unified_talent(con, selection$talent)
  if (!identical(active$talent_code[[1]], selection$talent)) {
    stop("The selected talent code is no longer active.", call. = FALSE)
  }
  dashboard_snapshot_files(con, selection$talent, scope, selection$start_date, selection$end_date)
}

dashboard_creator_lifecycle <- function(data, prepared = NULL) {
  if (!is.null(prepared)) {
    data$lifecycle <- prepared$lifecycle
    data$precomputed_charts <- prepared$charts
    return(data)
  }
  selection <- data$selection
  files <- dashboard_creator_files(selection, "lifecycle")
  data$lifecycle <- dashboard_build_lifecycle_data(
    talent_files = files,
    title_classifications = data$source_data$title_classifications,
    talent_folder = selection$name,
    start_date = selection$start_date,
    end_date = selection$end_date,
    include_reports = FALSE
  )
  data
}

dashboard_creator_audience <- function(data) {
  files <- dashboard_creator_files(data$selection, "audience")
  files$video_analytics <- data$source_data$latest_analytics
  demo <- video_demographic_prep(files, talent = data$selection$name)
  data$audience_summary <- dashboard_try(audience_age_gender_trends_prep(demo_df = demo, freq = "month"))
  data$audience_geography <- dashboard_try(dashboard_build_audience_geography(files$video_geography))
  data
}

dashboard_creator_content <- function(data, prepared = NULL) {
  analytics <- data$source_data$analytics
  monetary <- data$source_data$monetary
  content <- dashboard_video_content(analytics, monetary, data$selection$name, c("live", "video", "short"))
  data$source_data$content <- content
  if (!is.null(prepared)) {
    data$precomputed_charts <- prepared$charts
    return(c(data, prepared$content))
  }
  c(data, dashboard_content_results(analytics, monetary, content, reference_day = "Monday", min_topic_n = 3))
}

dashboard_creator_tabs <- function(applied_data) {
  prepared <- shiny::reactive(dashboard_creator_read(applied_data()$selection))
  lifecycle <- shiny::reactive({
    data <- applied_data()
    shiny::withProgress(message = "Calculating video performance over time", {
      dashboard_creator_lifecycle(data, prepared())
    })
  })
  audience <- shiny::reactive({
    data <- applied_data()
    shiny::withProgress(message = "Preparing audience summaries", {
      dashboard_creator_audience(data)
    })
  })
  content <- shiny::reactive(dashboard_creator_content(applied_data(), prepared()))
  story <- shiny::reactive({
    data <- content()
    data$audience_summary <- audience()$audience_summary
    data$audience_geography <- audience()$audience_geography
    dashboard_build_recommendations(data)
  })
  list(lifecycle = lifecycle, audience = audience, content = content, story = story)
}
