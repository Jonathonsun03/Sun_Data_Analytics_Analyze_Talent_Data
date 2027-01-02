# Rebuild keys and lineage using the production publisher, independent of CT100.
exchange_equal <- function(actual, expected, skip) {
  stopifnot(nrow(actual) == nrow(expected))
  for (column in setdiff(names(expected), skip)) {
    x <- actual[[column]]
    y <- expected[[column]]
    if (is.list(x) && is.list(y)) {
      x <- lapply(x, as.character)
      y <- lapply(y, as.character)
    }
    if (!isTRUE(all.equal(x, y, check.attributes = FALSE, tolerance = 0))) {
      stop("Invalid reconstructed column ", column)
    }
  }
}

exchange_validate_speakers <- function(sentences) {
  inferred <- sentences$inferred_speaker_turn_id
  explicit <- sentences$speaker_change[-1] | diff(sentences$speaker_turn_id) != 0
  stopifnot(
    nrow(sentences) > 0, !anyNA(explicit), !anyNA(inferred),
    inferred[1] == 1, all(diff(inferred) %in% 0:1),
    all(diff(inferred)[explicit] == 1),
    all(sentences$sentence_number == seq_len(nrow(sentences))),
    all(is.finite(sentences$start_sec)), all(is.finite(sentences$end_sec))
  )
}

exchange_validate <- function(folder, config) {
  meta <- jsonlite::read_json(file.path(folder, "track.json"))
  con <- duckdb_connect(db_path = file.path(folder, "snapshot.duckdb"), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  raw <- load_subtitle_track_for_backfill(con, meta$video_id, meta$language, meta$track_type)
  stopifnot(nrow(raw) == meta$rows, subtitle_sentence_source_checksum(raw) == meta$source_sha256)
  blocks <- subtitle_backfill_build_blocks(raw, meta, config)
  path <- DBI::dbQuoteString(con, file.path(folder, "delta.duckdb"))
  DBI::dbExecute(con, paste("ATTACH", path, "AS returned (READ_ONLY)"))
  s <- DBI::dbGetQuery(con, "SELECT * FROM returned.sentences ORDER BY sentence_number")
  b <- DBI::dbGetQuery(con, "SELECT * FROM returned.blocks ORDER BY block_number")
  if (!nrow(s)) return(exchange_validate_partial(b, blocks, raw, meta))
  exchange_validate_speakers(s)
  s$text <- s$sentence_text
  prepared <- prepare_subtitle_reconstruction_records(
    raw, blocks, dplyr::select(s, -subtitle_language, -subtitle_track_type, -source_scope, -pipeline_version),
    subtitle_sentence_single_value(s$pipeline_run_id, "run"),
    meta$pipeline, meta$scope
  )
  exchange_equal(s, prepared$sentence_rows, "created_at")
  exchange_equal(b, prepared$checkpoint_rows, c(
    "created_at", "updated_at", "completed_at", "attempt_count"
  ))
  for (i in seq_len(nrow(b))) {
    rows <- which(s$block_number == b$block_number[i])
    stopifnot(all(vapply(s$source_subtitle_unit_keys[rows], function(keys) {
      length(keys) > 0 && all(keys %in% b$source_subtitle_unit_keys[[i]])
    }, logical(1))))
  }
}

exchange_validate_partial <- function(b, blocks, raw, meta) {
  for (i in seq_len(nrow(b))) {
    row <- b[i, , drop = FALSE]
    block <- blocks[blocks$block_number == row$block_number, , drop = FALSE]
    stopifnot(
      nrow(block) == 1L, row$status == "complete", nzchar(row$punctuation_model),
      identical(subtitle_sentence_extract_words(block$model_input_text),
                subtitle_sentence_extract_words(row$punctuated_text))
    )
    expected <- subtitle_backfill_checkpoint_frame(
      raw, block, meta$source_sha256, row$pipeline_run_id, meta$pipeline, meta$scope,
      "complete", row$attempt_count, row$punctuated_text, row$punctuation_model
    )
    exchange_equal(row, expected, c("created_at", "updated_at", "completed_at"))
  }
}
