library(DBI)
library(dplyr)
library(here)
library(purrr)
library(stringr)
library(tibble)

source(here::here("r_scripts", "lib", "utils", "repo_env.R"))
source(here::here("r_scripts", "lib", "utils", "datalake_root.r"))
source(here::here("r_scripts", "lib", "duckdb", "db_connect.R"))
source(here::here(
  "r_scripts", "lib", "clean_data", "clean_subtitles", "clean_subtitles.R"
))
source(here::here(
  "r_scripts", "lib", "clean_data", "clean_subtitles", "punctuation_client.R"
))
source(here::here(
  "r_scripts", "lib", "clean_data", "clean_subtitles", "subtitle_units.R"
))
source(here::here("r_scripts", "lib", "duckdb", "subtitle_sentence_schema.R"))
source(here::here("r_scripts", "lib", "duckdb", "subtitle_sentence_publish.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_tracks.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_database.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_checkpoints.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_priority.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_inference.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_speakers.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_reconstruction.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_runtime.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_batch.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_gpu_pilot.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_progress.R"))
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_gpu_split.R"))

source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_recovery.R"))

run_backfill <- function() {
with_inference_machine({
load_repo_env(repo_root = here::here())

config <- subtitle_backfill_config()
cutoff_message <- "Eastern time cutoff reached. No more videos will start in this batch."
if (!config$dry_run && subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff)) {
  message(cutoff_message)
  return(0L)
}
gpu_pilot <- subtitle_gpu_pilot_settings(config)
two_gpu <- subtitle_backfill_gpu_enabled(config, gpu_pilot)
subtitle_backfill_start_budget(if (config$dry_run) 0 else config$max_runtime_sec)
if (!config$dry_run &&
    !subtitle_backfill_env_bool("SUBTITLE_BACKFILL_MARKERS_MANAGED", FALSE)) {
  subtitle_backfill_clear_stop_request(config$stop_request_path)
  subtitle_backfill_mark_active(config$active_marker_path)
  on.exit({
    try(subtitle_backfill_clear_active(config$active_marker_path), silent = TRUE)
    try(subtitle_backfill_clear_stop_request(config$stop_request_path), silent = TRUE)
  }, add = TRUE)
}

tracks <- subtitle_backfill_with_reader(
  config$db_path,
  config$collection_marker,
  function(con) {
    list_subtitle_backfill_tracks(
      con,
      talent_code = config$talent_code,
      video_id = config$video_id,
      pipeline_version = config$pipeline_version,
      source_scope = config$source_scope,
      exclude_current = !config$force
    )
  }
)
if (nrow(tracks) == 0L) {
  message("No subtitle tracks require backfill for the current selection.")
}

language_supported <- subtitle_language_is_english(
  tracks$subtitle_language,
  allow_unknown = config$allow_unknown_language
)
language_supported[is.na(language_supported)] <- FALSE
unsupported_tracks <- tracks[!language_supported, , drop = FALSE]
tracks <- tracks[language_supported, , drop = FALSE]
if (!is.null(gpu_pilot)) {
  tracks <- subtitle_gpu_pilot_tracks(tracks, config, gpu_pilot$ids)
} else if (!config$force) {
  tracks <- subtitle_backfill_prioritize_resumable_tracks(
    tracks, config$db_path, config$source_scope, config$pipeline_version
  )
}
if (config$max_videos > 0L) tracks <- utils::head(tracks, config$max_videos)

message("Subtitle sentence backfill configuration")
message("  database: ", config$db_path)
message("  mode: ", if (config$dry_run) "DRY RUN" else "EXECUTE")
message("  pipeline version: ", config$pipeline_version)
message("  model scheduling: ", if (two_gpu) "two-GPU handoff" else "serial or manual pilot")
message("  runtime budget seconds: ", config$max_runtime_sec)
if (!is.null(config$track_start_cutoff)) {
  message(
    "  stop starting videos at: ",
    format(config$track_start_cutoff, "%Y-%m-%d %H:%M:%S %Z")
  )
}
message("  selected tracks: ", nrow(tracks))
message(
  "  max new videos: ",
  if (config$max_new_videos == 0L) "all" else config$max_new_videos
)
message("  collection marker: ", config$collection_marker)
message("  selected raw rows: ", format(sum(tracks$raw_rows), big.mark = ","))
message("  unsupported-language tracks: ", nrow(unsupported_tracks))
message("  FullStop URL: ", config$punctuation_url)
message("  block target/max words: ", config$target_words, "/", config$max_words)
message("  per-block attempts: ", config$max_attempts)
message("  request pause seconds: ", config$request_pause_sec)
message("  retry failed checkpoints: ", config$retry_failed)
message("  force reconstruction: ", config$force)
message("  stop request: ", config$stop_request_path)
message("  active marker: ", config$active_marker_path)

if (config$dry_run) {
  print(utils::head(
    tracks[, c(
      "video_id", "talent_code", "content_type", "raw_rows", "title"
    )],
    25L
  ))
  message("Dry run complete. No model calls or database writes were made.")
  quit(save = "no", status = 0L)
}

if (nrow(tracks) > 0L && !subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff)) {
  subtitle_backfill_assert_running(config$stop_request_path)
  subtitle_gpu_start(ensure_inference_machine(config$punctuation_url))
  subtitle_backfill_assert_running(config$stop_request_path)
}

pilot_job <- NULL
if (!is.null(gpu_pilot) && !subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff)) {
  pilot_scratch <- tempfile("subtitle-gpu-pilot-")
  if (!dir.create(pilot_scratch, mode = "0700")) stop("Cannot create pilot scratch directory.")
  on.exit(unlink(pilot_scratch, recursive = TRUE), add = TRUE)
  subtitle_gpu_pilot_benchmark(tracks, config, gpu_pilot, pilot_scratch)
  on.exit(if (!is.null(pilot_job)) parallel::mccollect(pilot_job), add = TRUE)
}

subtitle_backfill_wait_for_collection(
  config$collection_marker,
  "starting the backfill run"
)
pipeline_run_id <- start_subtitle_backfill_run(config$db_path)
run_finished <- FALSE
stopped_by_request <- FALSE
runtime_budget_reached <- FALSE
track_start_cutoff_reached <- FALSE
on.exit({
  if (!run_finished) {
    try(
      finish_subtitle_backfill_run(
        config$db_path,
        pipeline_run_id,
        status = if (subtitle_backfill_stop_requested(config$stop_request_path)) "cancelled" else "failed",
        error_summary = if (subtitle_backfill_stop_requested(config$stop_request_path)) {
          conditionMessage(subtitle_backfill_stop_condition())
        } else "Backfill process ended before normal completion."
      ),
      silent = TRUE
    )
  }
}, add = TRUE)

gpu_worker <- if (two_gpu && nrow(tracks) > 0L &&
    !subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff)) {
  worker <- subtitle_gpu_start(subtitle_backfill_gpu_worker(config, pipeline_run_id))
  on.exit(worker$close(), add = TRUE)
  worker
}

gpu_unavailable <- FALSE
successful_tracks <- 0L
current_tracks <- 0L
failed_tracks <- 0L
requested_blocks <- 0L
reused_blocks <- 0L
failure_messages <- character()
started_at <- Sys.time()
examined_tracks <- 0L
new_videos_started <- 0L

if (!is.null(gpu_pilot) && !subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff)) {
  pilot_job <- subtitle_gpu_pilot_prefetch(tracks[1L, , drop = FALSE], config, gpu_pilot$endpoint)
}
for (track_index in seq_len(nrow(tracks))) {
  if (subtitle_backfill_stop_requested(config$stop_request_path)) {
    stop_condition <- subtitle_backfill_stop_condition()
    stopped_by_request <- TRUE
    runtime_budget_reached <- isTRUE(stop_condition$runtime_budget_reached)
    message(conditionMessage(stop_condition))
    break
  }
  if (subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff)) {
    track_start_cutoff_reached <- TRUE
    message(cutoff_message)
    break
  }
  track <- tracks[track_index, , drop = FALSE]
  if (!two_gpu && is.null(gpu_pilot) && !talent_work_allowed(track$talent_code[[1]])) next
  report_stage <- subtitle_backfill_progress_track(config$active_marker_path, pipeline_run_id, track, "main")
  report_stage(if (two_gpu) "waiting_fullstop" else "loading")
  punctuation_client <- punctuate_text
  if (!is.null(gpu_pilot)) {
    talent_assert_processing(track$talent_code[[1]])
    cached <- subtitle_gpu_pilot_collect(pilot_job, config)
    pilot_job <- NULL
    punctuation_client <- subtitle_gpu_pilot_replay(cached)
    if (track_index < nrow(tracks) &&
        !subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff)) {
      pilot_job <- subtitle_gpu_pilot_prefetch(
        tracks[track_index + 1L, , drop = FALSE], config, gpu_pilot$endpoint
      )
    }
    message("GPU pilot full-track FullStop ", track$video_id[[1L]], ": ",
            round(cached$seconds, 2), " s")
  }
  label <- paste0(
    "[",
    track_index,
    "/",
    nrow(tracks),
    "] ",
    track$video_id[[1]],
    " ",
    track$talent_code[[1]],
    " rows=",
    track$raw_rows[[1]]
  )
  message("")
  message(label, " - loading")

  attempt_id <- start_subtitle_backfill_attempt(
    config$db_path,
    pipeline_run_id,
    track,
    track_index,
    config$pipeline_version,
    config$source_scope
  )

  track_result <- tryCatch(
    {
      prefetched <- if (two_gpu) gpu_worker$take(track_index, track)
      if (!is.null(prefetched$error)) stop(prefetched$error)
      if (two_gpu) {
        subtitle_backfill_assert_running(config$stop_request_path)
        next_index <- track_index + 1L
        within_limit <- config$max_new_videos == 0L ||
          new_videos_started + 1L < config$max_new_videos
        if (next_index <= nrow(tracks) && within_limit &&
            !subtitle_backfill_track_start_cutoff_reached(config$track_start_cutoff) &&
            !identical(track$video_id[[1L]], tracks$video_id[[next_index]]) &&
            talent_work_allowed(tracks$talent_code[[next_index]])) {
          gpu_worker$submit(next_index, tracks[next_index, , drop = FALSE], config$track_start_cutoff)
        }
        punctuation_client <- subtitle_backfill_gpu_checkpoint_only
      }
      result <- subtitle_backfill_process_track(
        track, config, pipeline_run_id, label, punctuate_fn = punctuation_client,
        progress = report_stage,
        punctuating_stage = if (two_gpu) "validating" else "punctuating_serial"
      )
      if (two_gpu && identical(result$status, "published")) {
        result$requested_blocks <- prefetched$requested_blocks
        result$reused_blocks <- prefetched$reused_blocks
      }
      result
    },
    talent_processing_paused = function(error) {
      list(status = "cancelled", error = error, examined = FALSE, is_new = FALSE)
    },
    subtitle_backfill_stop_requested = function(error) {
      list(status = "cancelled", error = error, examined = FALSE, is_new = FALSE)
    },
    error = function(error) {
      list(status = "failed", error = error, examined = FALSE, is_new = FALSE)
    }
  )
  finish_subtitle_backfill_attempt(config$db_path, attempt_id, track_result)
  report_stage(track_result$status)
  if (isTRUE(track_result$examined)) examined_tracks <- examined_tracks + 1L
  # A failed FullStop handoff also consumes a bounded test slot.
  if (isTRUE(track_result$is_new) || (two_gpu && identical(track_result$status, "failed"))) {
    new_videos_started <- new_videos_started + 1L
  }

  if (identical(track_result$status, "cancelled")) {
    stopped_by_request <- TRUE
    runtime_budget_reached <- isTRUE(track_result$error$runtime_budget_reached)
    message(label, " - ", conditionMessage(track_result$error))
    break
  } else if (identical(track_result$status, "current")) {
    current_tracks <- current_tracks + 1L
    message(label, " - already current; skipped")
  } else if (identical(track_result$status, "published")) {
    successful_tracks <- successful_tracks + 1L
    requested_blocks <- requested_blocks + track_result$requested_blocks
    reused_blocks <- reused_blocks + track_result$reused_blocks
    message(
      label,
      " - published sentences=",
      track_result$sentences,
      " blocks=",
      track_result$blocks,
      " requested=",
      track_result$requested_blocks,
      " reused=",
      track_result$reused_blocks
    )
  } else {
    failed_tracks <- failed_tracks + 1L
    failure_text <- paste0(label, " - FAILED: ", conditionMessage(track_result$error))
    failure_messages <- c(failure_messages, failure_text)
    message(failure_text)
    if (two_gpu && !subtitle_backfill_stop_requested(config$stop_request_path) &&
        !gpu_worker$healthy()) {
      gpu_unavailable <- TRUE
      message("Inference health check failed after track failure; ending batch before another track.")
      break
    }
  }

  elapsed_minutes <- as.numeric(difftime(Sys.time(), started_at, units = "mins"))
  message(
    "Progress: published=",
    successful_tracks,
    " current=",
    current_tracks,
    " failed=",
    failed_tracks,
    " elapsed_min=",
    sprintf("%.1f", elapsed_minutes)
  )
  if (config$max_new_videos > 0L &&
      new_videos_started >= config$max_new_videos) {
    break
  }
}

summary_text <- paste0(
  "backlog_at_start=",
  nrow(tracks),
  "; batch_limit=",
  if (config$max_new_videos == 0L) "all" else config$max_new_videos,
  "; attempted=",
  new_videos_started,
  "; completed=",
  successful_tracks,
  "; skipped_current=",
  current_tracks,
  "; failed=",
  failed_tracks,
  "; requested_blocks=",
  requested_blocks,
  "; reused_blocks=",
  reused_blocks,
  "; stopped_by_request=",
  tolower(as.character(stopped_by_request)),
  "; runtime_budget_reached=",
  tolower(as.character(runtime_budget_reached))
)
if (track_start_cutoff_reached) {
  summary_text <- paste0(summary_text, "; track_start_cutoff_reached=true")
}
if (length(failure_messages) > 0L) {
  summary_text <- paste(
    summary_text,
    paste(utils::head(failure_messages, 10L), collapse = " | "),
    sep = "; "
  )
}
summary_text <- substr(summary_text, 1L, 1000L)
if (!stopped_by_request) {
  subtitle_backfill_wait_for_collection(
    config$collection_marker,
    "finishing the backfill run"
  )
}
finish_subtitle_backfill_run(
  config$db_path,
  pipeline_run_id,
  status = if (stopped_by_request && !runtime_budget_reached) {
    "cancelled"
  } else if (failed_tracks == 0L) {
    "completed"
  } else {
    "failed"
  },
  error_summary = summary_text
)
run_finished <- TRUE

message("")
message("Subtitle sentence backfill finished: ", summary_text)
if (gpu_unavailable && subtitle_backfill_env_bool("SUBTITLE_BACKFILL_STOP_AT_2PM_ET")) {
  subtitle_gpu_outage("Inference health check failed.", successful_tracks > 0L)
}
# Return through the lifecycle scope before exiting, so its on.exit cleanup runs.
subtitle_backfill_exit_status(successful_tracks, failed_tracks, stopped_by_request)

})
}
backfill_exit_status <- tryCatch(
  subtitle_gpu_recover(run_backfill),
  subtitle_backfill_stop_requested = function(error) {
    message(conditionMessage(error))
    0L
  }
)
quit(save = "no", status = backfill_exit_status)
