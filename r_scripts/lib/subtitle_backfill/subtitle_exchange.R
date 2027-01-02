# Read-only CT104 inventory and single-track exports for the subtitle-v1 worker.
exchange_track <- function(con, config, video_id = NULL) {
  tracks <- list_subtitle_backfill_tracks(
    con, video_id = video_id, exclude_current = TRUE,
    pipeline_version = config$pipeline_version, source_scope = config$source_scope
  )
  supported <- subtitle_language_is_english(tracks$subtitle_language, allow_unknown = FALSE)
  valid <- supported & nzchar(tracks$subtitle_track_type) & !is.na(tracks$subtitle_track_type)
  tracks <- tracks[which(valid), , drop = FALSE]
  if (!nrow(tracks)) return(NULL)
  tracks <- subtitle_backfill_prioritize_resumable_tracks(
    tracks, config$db_path, config$source_scope, config$pipeline_version
  )
  tracks[1L, , drop = FALSE]
}

exchange_seed_checkpoints <- function(con, db_path, track) {
  path <- subtitle_backfill_checkpoint_path(db_path, track$video_id)
  if (!file.exists(path)) return(invisible(NULL))
  rows <- readRDS(path)
  if (!subtitle_backfill_cache_matches_track(
    rows, track, "full_track", "subtitle_sentence_v2"
  )) return(invisible(NULL))
  rows <- dplyr::filter(
    rows, .data$video_id == track$video_id, .data$talent_code == track$talent_code,
    .data$subtitle_language == track$subtitle_language,
    .data$subtitle_track_type == track$subtitle_track_type,
    .data$source_scope == "full_track", .data$pipeline_version == "subtitle_sentence_v2",
    .data$source_checksum_sha256 == track$source_checksum_sha256, .data$status == "complete"
  )
  subtitle_sentence_register_frame(con, "local_blocks", rows)
  on.exit(subtitle_sentence_unregister_frame(con, "local_blocks"))
  DBI::dbExecute(con, paste(
    "INSERT OR IGNORE INTO pilot.ops.subtitle_reconstruction_blocks BY NAME",
    "SELECT * FROM local_blocks"
  ))
}

exchange_snapshot <- function(con, config, track, folder) {
  quote <- function(x) as.character(DBI::dbQuoteString(con, x))
  execute <- function(...) DBI::dbExecute(con, paste(...))
  talent_assert_processing(c(track$talent_code, track$channel_id))
  source <- load_subtitle_track_for_backfill(
    con, track$video_id, track$subtitle_language, track$subtitle_track_type
  )
  stopifnot(identical(subtitle_sentence_source_checksum(source), track$source_checksum_sha256))
  execute("ATTACH", quote(file.path(folder, "snapshot.duckdb")), "AS pilot (READ_WRITE)")
  for (schema in c("catalog", "text", "ops")) execute("CREATE SCHEMA pilot.", schema)
  video <- paste("video_id =", quote(track$video_id))
  scope <- paste(video, "AND subtitle_language =", quote(track$subtitle_language),
                 "AND subtitle_track_type =", quote(track$subtitle_track_type))
  tables <- c(
    "catalog.channels" = paste("channel_id =", quote(track$channel_id)),
    "catalog.talents" = paste("talent_code =", quote(track$talent_code)),
    "catalog.videos" = video, "text.subtitle_units" = scope,
    "text.subtitle_sentence_units" = scope, "ops.subtitle_reconstruction_blocks" = scope,
    "ops.subtitle_backfill_attempts" = scope, "ops.pipeline_runs" = "FALSE"
  )
  for (table in names(tables)) {
    parts <- strsplit(table, ".", fixed = TRUE)[[1]]
    ddl <- DBI::dbGetQuery(con, paste(
      "SELECT sql FROM duckdb_tables() WHERE database_name=current_database()",
      "AND schema_name=? AND table_name=?"
    ), params = as.list(parts))$sql
    stopifnot(length(ddl) == 1L)
    execute(sub("^CREATE TABLE ", "CREATE TABLE pilot.", ddl))
    execute(paste0("INSERT INTO pilot.", table), "SELECT * FROM", table, "WHERE", tables[[table]])
  }
  exchange_seed_checkpoints(con, config$db_path, track)
  execute(
    "INSERT INTO pilot.ops.pipeline_runs SELECT * FROM ops.pipeline_runs WHERE pipeline_run_id IN (",
    "SELECT pipeline_run_id FROM pilot.text.subtitle_sentence_units UNION",
    "SELECT pipeline_run_id FROM pilot.ops.subtitle_reconstruction_blocks UNION",
    "SELECT batch_pipeline_run_id FROM pilot.ops.subtitle_backfill_attempts UNION",
    "SELECT publication_pipeline_run_id FROM pilot.ops.subtitle_backfill_attempts)"
  )
  execute("DETACH pilot")
  jsonlite::write_json(list(
    video_id = track$video_id, channel_id = track$channel_id, talent_code = track$talent_code,
    language = track$subtitle_language, track_type = track$subtitle_track_type,
    rows = as.integer(track$raw_rows), scope = config$source_scope,
    pipeline = config$pipeline_version, source_sha256 = track$source_checksum_sha256
  ), file.path(folder, "track.json"), auto_unbox = TRUE)
}
