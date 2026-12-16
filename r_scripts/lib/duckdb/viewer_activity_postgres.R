viewer_pg_stage_values <- function(rows) {
  # RPostgres stores integer64 bits in doubles. DuckDB's appender can
  # interpret those bits as tiny floats. Cast decimal text into BIGINT
  # after creating the typed destination to preserve every integer.
  counts <- vapply(rows, inherits, logical(1), what = "integer64")
  rows[counts] <- lapply(rows[counts], as.character)
  rows
}

# A private DuckDB computes the existing four relations from one PostgreSQL snapshot.
viewer_pg_check_pauses <- function(paused) {
  if (!setequal(paused, talent_paused_codes())) {
    stop("Processing controls changed during the viewer refresh. Retry the batch.")
  }
}

viewer_pg_stage <- function(pg, duck, target, query, paused) {
  viewer_pg_check_pauses(paused)
  message("Reading ", target)
  parts <- strsplit(target, ".", fixed = TRUE)[[1]]
  id <- DBI::Id(schema = parts[1], table = parts[2])
  DBI::dbExecute(pg, paste("DECLARE viewer_input NO SCROLL CURSOR FOR", query))
  repeat {
    rows <- DBI::dbGetQuery(pg, "FETCH FORWARD 50000 FROM viewer_input")
    if (!DBI::dbExistsTable(duck, id)) DBI::dbCreateTable(duck, id, rows)
    if (!nrow(rows)) break
    viewer_pg_check_pauses(paused)
    rows <- viewer_pg_stage_values(rows)
    DBI::dbAppendTable(duck, id, rows)
  }
  DBI::dbExecute(pg, "CLOSE viewer_input")
}

# The first publication must carry forward the last frozen rows for paused
# talents. Later refreshes use only the PostgreSQL copy.
viewer_pg_seed_paused <- function(pg, duck, paused, preview) {
  source <- duckdb_connect(db_path = talent_lakehouse_db_path(), read_only = TRUE)
  on.exit(DBI::dbDisconnect(source, shutdown = TRUE), add = TRUE)
  codes <- paste(DBI::dbQuoteString(source, paused), collapse = ", ")
  for (table in c("viewer_video_activity", "viewer_profiles")) {
    id <- DBI::Id(schema = "analysis", table = table)
    query <- paste0("SELECT * FROM analysis.", table, " WHERE talent_code IN (", codes, ")")
    cursor <- DBI::dbSendQuery(source, query)
    tryCatch({
      repeat {
        batch <- DBI::dbFetch(cursor, n = 50000)
        if (!nrow(batch)) break
        viewer_pg_check_pauses(paused)
        DBI::dbAppendTable(duck, id, batch)
        if (!preview) DBI::dbAppendTable(pg, id, batch, copy = TRUE)
      }
    }, finally = DBI::dbClearResult(cursor))
  }
  if (preview) return(invisible(NULL))
  runs <- DBI::dbGetQuery(duck, paste(
    "SELECT pipeline_run_id FROM analysis.viewer_video_activity",
    "UNION SELECT pipeline_run_id FROM analysis.viewer_profiles"
  ))
  for (key in runs$pipeline_run_id) {
    sql <- "SELECT * FROM ops.pipeline_runs WHERE pipeline_run_id = "
    prior <- DBI::dbGetQuery(pg, paste0(sql, "$1"), params = list(key))
    if (nrow(prior)) next
    run <- DBI::dbGetQuery(source, paste0(sql, "?"), params = list(key))
    stopifnot(nrow(run) == 1L, identical(run$status, "completed"))
    DBI::dbAppendTable(pg, DBI::Id(schema = "ops", table = "pipeline_runs"), run)
  }
}

viewer_pg_inputs <- function(pg, duck, paused, preview = TRUE) {
  for (schema in c("catalog", "clean", "text")) {
    DBI::dbExecute(duck, paste("CREATE SCHEMA", schema))
  }
  init_viewer_activity_schema(duck)
  inputs <- list(
    catalog.talents = "talent_code, active",
    catalog.videos = "talent_code, channel_id, video_id, actual_start_at, published_at",
    clean.public_subscriber_snapshots = paste(
      "talent_code, subscriber_channel_id, subscribed_at, snapshot_date, ingested_at"
    ),
    text.chat_messages = paste(
      "talent_code, channel_id, video_id, user_id, username, message_type, time_in_seconds"
    )
  )
  codes <- paste(DBI::dbQuoteString(pg, paused), collapse = ", ")
  if (length(paused)) {
    exists <- DBI::dbExistsTable(pg, DBI::Id(schema = "analysis", table = "global_viewer_profiles"))
    first <- !exists || !DBI::dbGetQuery(pg, paste(
      "SELECT EXISTS (SELECT FROM analysis.global_viewer_profiles) AS populated"
    ))$populated
    if (first) {
      viewer_pg_seed_paused(pg, duck, paused, preview)
    } else {
      for (target in c("analysis.viewer_video_activity", "analysis.viewer_profiles")) {
        sql <- paste0("SELECT * FROM ", target, " WHERE talent_code IN (", codes, ")")
        viewer_pg_stage(pg, duck, target, sql, paused)
      }
    }
  }
  for (target in names(inputs)) {
    sql <- paste("SELECT", inputs[[target]], "FROM", target)
    if (length(paused) && target != "catalog.talents") {
      sql <- paste0(sql, " WHERE talent_code NOT IN (", codes, ")")
    }
    viewer_pg_stage(pg, duck, target, sql, paused)
  }
}

viewer_pg_refresh <- function(pg, memberships, checksum, mode) {
  stopifnot(mode %in% c("preview", "rollback", "apply"))
  if (!nzchar(Sys.getenv("TALENT_CONTROL_ROOT"))) stop("Set TALENT_CONTROL_ROOT")
  paused <- talent_paused_codes()
  processed <- file.path(dirname(get_datalake_root()), "Processed")
  scratch <- tempfile("viewer-", tmpdir = Sys.getenv("SDA_VIEWER_SCRATCH", processed))
  if (mode == "rollback") before <- viewer_pg_counts(pg)
  if (!dir.create(scratch, mode = "0700")) stop("Cannot create private viewer workspace")
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  duck <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(scratch, "batch.duckdb"))
  on.exit(DBI::dbDisconnect(duck, shutdown = TRUE), add = TRUE, after = FALSE)
  DBI::dbWithTransaction(pg, {
    DBI::dbExecute(pg, "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ")
    if (mode != "preview") {
      locked <- DBI::dbGetQuery(pg, "SELECT pg_try_advisory_xact_lock(773501, 6) AS ok")
      if (!isTRUE(locked$ok)) stop("A viewer publication is already running")
    }
    viewer_pg_inputs(pg, duck, paused, preview = mode == "preview")
    viewer_pg_check_pauses(paused)
    result <- publish_viewer_activity(duck, memberships, checksum, dry_run = FALSE)
    viewer_pg_check_pauses(paused)
    if (mode != "preview") {
      viewer_pg_publish(pg, duck, result, paused)
      if (mode == "rollback") DBI::dbBreak()
    }
  })
  if (mode == "rollback") {
    present <- DBI::dbGetQuery(
      pg, "SELECT 1 FROM ops.pipeline_runs WHERE pipeline_run_id = $1",
      params = list(result$pipeline_run_id)
    )
    if (nrow(present) || !identical(before, viewer_pg_counts(pg))) {
      stop("Post-rollback viewer counts or run history changed")
    }
    message("Verified rollback of all four viewer tables and the publication run.")
  }
  result$published <- identical(mode, "apply")
  result
}
