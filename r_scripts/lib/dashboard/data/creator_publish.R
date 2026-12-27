# Nightly only. Shiny loads the reader, never this publisher.
dashboard_creator_build <- function(overview) {
  key <- dashboard_creator_key(overview$selection)
  if (is.null(key)) stop("No eligible PostgreSQL publication for this selection")
  talent_assert_processing(key$code)
  lifecycle <- dashboard_creator_lifecycle(overview)
  talent_assert_processing(key$code)
  content <- dashboard_creator_content(overview)
  fields <- c("content_strategy", "weekday_summary", "weekend_weekday_distribution",
              "topic_weekday_summary")
  charts <- list()
  for (chart in c("age", "momentum", "short", "video", "live", "longevity",
                  "topics", "tags", "collaboration")) {
    data <- if (chart %in% c("topics", "tags", "collaboration")) content else lifecycle
    charts[[chart]] <- tryCatch(
      dashboard_creator_chart_payload(dashboard_creator_chart(data, chart)),
      error = function(e) {
        message(key$code, " ", chart, " uses live rendering: ", conditionMessage(e))
        NULL
      }
    )
  }
  audience <- NULL
  if (key$version == 2L) {
    talent_assert_processing(key$code)
    audience <- dashboard_audience_build(overview)
  }
  list(key = key, lifecycle = lifecycle$lifecycle, content = content[fields], audience = audience,
       charts = charts, plotly_version = as.character(utils::packageVersion("plotly")))
}

dashboard_creator_publish <- function(bundle, directory, checkpoint) {
  key <- bundle$key
  if (!dashboard_creator_valid(bundle, key)) stop("Incomplete Creator bundle")
  target <- file.path(directory, paste0(key$code, ".rds"))
  dashboard_creator_write(bundle, target, checkpoint)
}

dashboard_creator_write <- function(bundle, target, checkpoint) {
  directory <- dirname(target)
  stage <- tempfile(pattern = ".creator-", tmpdir = directory)
  on.exit(unlink(stage), add = TRUE)
  saveRDS(bundle, stage, version = 3, compress = TRUE)
  if (!Sys.chmod(stage, "0600")) stop("Could not restrict Creator file access")
  if (!identical(readRDS(stage), bundle)) stop("Creator round trip failed")
  checkpoint()
  if (!file.rename(stage, target)) stop("Could not publish Creator bundle")
  invisible(target)
}

dashboard_creator_refresh_one <- function(db, row, directory, revision) {
  code <- row$talent_code[[1]]
  ids <- c(code, row$talent_name[[1]])
  if (!talent_work_allowed(ids) || paste0("paused:", code) %in% revision$source_name) {
    message(code, " paused, preserving prior results")
    return(invisible(NULL))
  }
  dates <- c(row$earliest_analytics_snapshot_date, row$latest_analytics_snapshot_date)
  if (anyNA(dates)) {
    message(code, " has no snapshots")
    return(invisible(NULL))
  }
  selection <- list(backend = "postgres", talent = code, revision = revision,
                    start_date = dates[1], end_date = dates[2])
  checkpoint <- function() {
    talent_assert_processing(ids)
    if (!identical(dashboard_revision(db), revision)) stop("Source publication changed")
  }
  overview <- dashboard_overview_read(selection, directory)
  if (is.null(overview)) {
    message(code, " computing Overview ", dates[1], " through ", dates[2])
    overview <- dashboard_creator_overview(db, code, dates[1], dates[2], "postgres")
    key <- dashboard_creator_key(selection)
    if (!dashboard_overview_valid(overview, key)) stop("Invalid Overview or changed publication")
    dashboard_creator_write(
      list(format = 1L, key = key, data = overview),
      file.path(directory, paste0(code, ".overview.rds")), checkpoint
    )
  }
  if (!is.null(dashboard_creator_read(selection, directory))) {
    message(code, " already current")
    return(invisible(NULL))
  }
  checkpoint()
  bundle <- dashboard_creator_build(overview)
  dashboard_creator_publish(bundle, directory, checkpoint)
  message(code, " published ", nrow(bundle$lifecycle$video_summary), " videos, ",
          length(bundle$charts) + length(bundle$audience$charts), " ready charts")
}

dashboard_community_refresh_one <- function(db, row, directory, revision) {
  code <- row$talent_code[[1]]
  ids <- c(code, row$talent_name[[1]])
  if (!talent_work_allowed(ids)) return(invisible(NULL))
  scope <- list(
    talent_code = code, minimum_messages = 1L,
    start_date = row$earliest_chat_date, end_date = row$latest_chat_date
  )
  key <- dashboard_community_key(scope, revision)
  if (is.null(key) || !is.null(dashboard_community_read(scope, revision, directory))) {
    return(invisible(NULL))
  }
  data <- dashboard_load_community_data(
    db, code, scope$start_date, scope$end_date, backend = "postgres", defer_details = TRUE
  )
  if (!dashboard_community_valid(data, key)) stop("Invalid Community Overview")
  dashboard_creator_write(
    list(format = 1L, key = key, data = data),
    file.path(directory, paste0(code, ".rds")),
    function() {
      talent_assert_processing(ids)
      if (!identical(dashboard_revision(db), revision)) stop("Source publication changed")
    }
  )
  message(code, " published Community Overview")
}

dashboard_creator_refresh <- function() {
  load_repo_env(repo_root = here::here())
  if (!nzchar(Sys.getenv("TALENT_CONTROL_ROOT")) ||
      !nzchar(Sys.getenv("TALENT_CONTROL_MOUNT"))) stop("Missing lifecycle configuration")
  talent_control_records()
  db <- dashboard_client_database("postgres")
  revision <- dashboard_revision(db)
  if (!"publication" %in% revision$source_name) stop("Run the dashboard publisher first")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  failed <- dashboard_refresh_catalog(
    db, revision, dashboard_unified_talent_catalog(db),
    dashboard_creator_directory(), dashboard_creator_refresh_one
  )
  if (Sys.getenv("SDA_COMMUNITY_PRECOMPUTE") == "1") {
    failed <- c(failed, dashboard_refresh_catalog(
      db, revision, dashboard_community_talent_catalog(db, "postgres"),
      dashboard_community_directory(), dashboard_community_refresh_one
    ))
  }
  if (length(failed)) stop("Dashboard precomputation failed for ", paste(failed, collapse = ", "))
}

dashboard_refresh_catalog <- function(db, revision, catalog, directory, refresh_one) {
  if (!dir.exists(dirname(directory))) stop("Dashboard socket directory unavailable")
  if (!dir.exists(directory) && !dir.create(directory, mode = "0700")) {
    stop("Cannot create private dashboard directory")
  }
  if (!dashboard_creator_private(directory)) {
    stop("Dashboard directory must be private to the dashboard account")
  }
  failed <- character()
  for (i in seq_len(nrow(catalog))) {
    code <- catalog$talent_code[i]
    tryCatch(
      refresh_one(db, catalog[i, ], directory, revision),
      talent_processing_paused = function(e) message(code, " paused during preparation"),
      error = function(e) {
        message(code, " skipped: ", conditionMessage(e))
        failed <<- c(failed, code)
      }
    )
  }
  failed
}
