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
  if (!is.null(dashboard_creator_read(selection, directory))) {
    message(code, " already current")
    return(invisible(NULL))
  }
  message(code, " computing ", dates[1], " through ", dates[2])
  overview <- dashboard_creator_overview(db, code, dates[1], dates[2], "postgres")
  if (!identical(overview$selection$revision, revision)) stop("Source publication changed")
  bundle <- dashboard_creator_build(overview)
  dashboard_creator_publish(bundle, directory, function() {
    talent_assert_processing(ids)
    if (!identical(dashboard_revision(db), revision)) stop("Source publication changed")
  })
  message(code, " published ", nrow(bundle$lifecycle$video_summary), " videos, ",
          length(bundle$charts) + length(bundle$audience$charts), " ready charts")
}

dashboard_creator_refresh <- function() {
  load_repo_env(repo_root = here::here())
  if (!nzchar(Sys.getenv("TALENT_CONTROL_ROOT")) ||
      !nzchar(Sys.getenv("TALENT_CONTROL_MOUNT"))) stop("Missing lifecycle configuration")
  talent_control_records()
  db <- dashboard_client_database("postgres")
  revision <- dashboard_revision(db)
  if (!"publication" %in% revision$source_name) stop("Run the dashboard publisher first")
  catalog <- dashboard_unified_talent_catalog(db)
  directory <- dashboard_creator_directory()
  if (!dir.exists(dirname(directory))) stop("Dashboard socket directory unavailable")
  if (!dir.exists(directory) && !dir.create(directory, mode = "0700")) {
    stop("Cannot create private Creator directory")
  }
  if (!dashboard_creator_private(directory)) {
    stop("Creator directory must be private to the dashboard account")
  }
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  failed <- character()
  for (i in seq_len(nrow(catalog))) {
    code <- catalog$talent_code[i]
    tryCatch(
      dashboard_creator_refresh_one(db, catalog[i, ], directory, revision),
      talent_processing_paused = function(e) message(code, " paused during preparation"),
      error = function(e) {
        message(code, " skipped: ", conditionMessage(e))
        failed <<- c(failed, code)
      }
    )
  }
  if (length(failed)) stop("Creator precomputation failed for ", paste(failed, collapse = ", "))
}
