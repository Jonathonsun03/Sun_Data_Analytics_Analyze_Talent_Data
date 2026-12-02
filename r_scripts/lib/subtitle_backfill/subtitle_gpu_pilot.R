# Manual pilot. The runner publishes only after serial and split inference agree.

subtitle_gpu_pilot_settings <- function(config) {
  selection <- Sys.getenv("SUBTITLE_GPU_PILOT_IDS")
  endpoint <- Sys.getenv("SUBTITLE_GPU_PILOT_URL")
  if (!nzchar(selection) && !nzchar(endpoint)) return(NULL)
  ids <- strsplit(selection, ",", fixed = TRUE)[[1L]]
  managed <- subtitle_backfill_env_bool("SUBTITLE_BACKFILL_MARKERS_MANAGED")
  if (length(ids) < 2L || length(ids) > 3L || anyDuplicated(ids) ||
      !all(grepl("^[A-Za-z0-9_-]{11}$", ids)) ||
      !grepl("^http://127[.]0[.]0[.]1:[0-9]{2,5}/v1/punctuate$", endpoint) ||
      config$dry_run || !managed || config$force || config$retry_failed ||
      !config$speaker_turns_enabled || !is.null(config$video_id) ||
      !is.null(config$talent_code) || config$max_videos != 0L ||
      config$max_new_videos != 0L || config$max_runtime_sec <= 0 ||
      config$max_runtime_sec > 5400) {
    stop("GPU pilot requires 2–3 explicit IDs, a loopback punctuation URL, and the standard --execute wrapper with a runtime budget of at most 5,400 seconds.", call. = FALSE)
  }
  list(ids = ids, endpoint = endpoint)
}

subtitle_gpu_pilot_tracks <- function(tracks, config, ids) {
  already_published <- subtitle_backfill_with_reader(
    config$db_path, config$collection_marker, function(con) {
      placeholders <- paste(rep("?", length(ids)), collapse = ", ")
      DBI::dbGetQuery(con, paste(
        "SELECT DISTINCT video_id FROM text.subtitle_sentence_units",
        "WHERE video_id IN (", placeholders, ")"
      ), params = as.list(ids))$video_id
    }
  )
  selected <- tracks[tracks$video_id %in% ids, , drop = FALSE]
  if (length(already_published) || nrow(selected) != length(ids) ||
      anyDuplicated(selected$video_id) || !all(ids %in% selected$video_id) ||
      any(selected$raw_rows > 4000L)) {
    stop("Each GPU pilot ID must have exactly one eligible unpublished track of at most 4,000 raw rows.", call. = FALSE)
  }
  selected[match(ids, selected$video_id), , drop = FALSE]
}

subtitle_gpu_pilot_fingerprint <- function(raw_units, sentences) {
  list(
    source = subtitle_sentence_source_checksum(raw_units),
    sentences = as.data.frame(sentences[, c(
      "text", "start_sec", "end_sec", "speaker_turn_id",
      "speaker_change", "inferred_speaker_turn_id", "punctuation_model"
    )])
  )
}

subtitle_gpu_pilot_stage <- function(track, config, scratch, punctuate_fn = punctuate_text,
                                     expected = NULL) {
  fingerprint <- NULL
  started <- proc.time()[["elapsed"]]
  result <- subtitle_backfill_process_track(
    track, config, NA_character_, paste("GPU pilot", track$video_id[[1L]]),
    punctuate_fn = punctuate_fn, checkpoint_dir = scratch,
    preview_rows = 48L,
    check_sentences = function(raw_units, sentences) {
      fingerprint <<- subtitle_gpu_pilot_fingerprint(raw_units, sentences)
      if (!is.null(expected) && !identical(expected, fingerprint)) {
        stop("GPU pilot source, punctuation, timing, or speaker output differed from the serial reference.", call. = FALSE)
      }
    }
  )
  if (!identical(result$status, "validated")) {
    if (!is.null(result$error)) stop(result$error)
    stop("A GPU pilot track became current before validation.", call. = FALSE)
  }
  list(result = result, fingerprint = fingerprint, seconds = proc.time()[["elapsed"]] - started)
}

subtitle_gpu_pilot_prefetch <- function(track, config, endpoint, preview_rows = NULL) {
  talent_assert_processing(track$talent_code[[1L]])
  raw <- subtitle_backfill_with_reader(
    config$db_path, config$collection_marker, function(con) {
      load_subtitle_track_for_backfill(
        con, track$video_id[[1L]], track$subtitle_language[[1L]],
        track$subtitle_track_type[[1L]]
      )
    }
  )
  if (!is.null(preview_rows)) raw <- utils::head(raw, preview_rows)
  blocks <- subtitle_backfill_build_blocks(raw, track, config)
  texts <- unique(blocks$model_input_text)
  parallel::mcparallel({
    responses <- vector("list", length(texts))
    started <- proc.time()[["elapsed"]]
    for (i in seq_along(texts)) {
      subtitle_backfill_assert_running(config$stop_request_path)
      response <- httr::POST(
        endpoint, httr::timeout(min(30, config$timeout_sec)), encode = "json",
        handle = httr::handle(endpoint), body = list(text = trimws(texts[[i]]))
      )
      httr::stop_for_status(response)
      parsed <- parse_punctuation_response(httr::content(response, as = "text", encoding = "UTF-8"))
      if (!identical(parsed$model, "oliverguhr/fullstop-punctuation-multilang-large")) {
        stop("GPU pilot worker returned an unexpected punctuation model.", call. = FALSE)
      }
      responses[[i]] <- parsed
      if (config$request_pause_sec > 0) Sys.sleep(config$request_pause_sec)
    }
    list(texts = texts, responses = responses, seconds = proc.time()[["elapsed"]] - started)
  }, silent = TRUE)
}

subtitle_gpu_pilot_collect <- function(job, config) {
  jobs <- parallel::mccollect(job)
  subtitle_backfill_assert_running(config$stop_request_path)
  cached <- if (length(jobs)) jobs[[1L]] else NULL
  if (!is.list(cached)) stop("GPU pilot FullStop worker failed: ", as.character(cached))
  cached
}

subtitle_gpu_pilot_replay <- function(cached) {
  force(cached)
  function(text, ...) {
    position <- match(text, cached$texts)
    if (is.na(position)) stop("GPU pilot input changed after prefetch.", call. = FALSE)
    cached$responses[[position]]
  }
}

subtitle_gpu_pilot_benchmark <- function(tracks, config, pilot, scratch) {
  health_url <- sub("/v1/punctuate$", "/health", pilot$endpoint)
  health <- httr::GET(health_url, httr::timeout(5))
  httr::stop_for_status(health)
  device <- httr::content(health, as = "parsed")$device
  if (!is.character(device) || length(device) != 1L || !grepl("GTX 1060", device)) {
    stop("GPU pilot requires a FullStop worker reporting the GTX 1060.", call. = FALSE)
  }
  job <- NULL
  on.exit(if (!is.null(job)) parallel::mccollect(job), add = TRUE)
  baseline_dir <- file.path(scratch, "serial")
  split_dir <- file.path(scratch, "split")
  serial_started <- proc.time()[["elapsed"]]
  baseline <- lapply(seq_len(nrow(tracks)), function(i) {
    subtitle_backfill_assert_running(config$stop_request_path)
    punctuation_seconds <- 0
    timed_punctuation <- function(...) {
      started <- proc.time()[["elapsed"]]
      on.exit(punctuation_seconds <<- punctuation_seconds + proc.time()[["elapsed"]] - started)
      punctuate_text(...)
    }
    stage <- subtitle_gpu_pilot_stage(
      tracks[i, , drop = FALSE], config, baseline_dir, timed_punctuation
    )
    message(
      "GPU pilot serial ", tracks$video_id[[i]], ": ", round(stage$seconds, 2),
      " s, FullStop requests ", round(punctuation_seconds, 2), " s"
    )
    stage$fingerprint
  })
  serial_seconds <- proc.time()[["elapsed"]] - serial_started
  message("GPU pilot serial inference wall time: ", round(serial_seconds, 2), " s")

  split_started <- proc.time()[["elapsed"]]
  job <- subtitle_gpu_pilot_prefetch(tracks[1L, , drop = FALSE], config, pilot$endpoint, 48L)
  for (i in seq_len(nrow(tracks))) {
    cached <- subtitle_gpu_pilot_collect(job, config)
    job <- NULL
    if (i < nrow(tracks)) {
      job <- subtitle_gpu_pilot_prefetch(tracks[i + 1L, , drop = FALSE], config, pilot$endpoint, 48L)
    }
    stage <- subtitle_gpu_pilot_stage(
      tracks[i, , drop = FALSE], config, split_dir,
      subtitle_gpu_pilot_replay(cached), expected = baseline[[i]]
    )
    message(
      "GPU pilot split ", tracks$video_id[[i]], ": FullStop ", round(cached$seconds, 2),
      " s, validation and speaker processing ", round(stage$seconds, 2), " s, parity passed"
    )
  }
  split_seconds <- proc.time()[["elapsed"]] - split_started
  message("GPU pilot split inference wall time: ", round(split_seconds, 2), " s")

  invisible(NULL)
}
