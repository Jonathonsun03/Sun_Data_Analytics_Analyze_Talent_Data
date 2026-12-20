source(file.path("r_scripts", "lib", "utils", "datalake_root.r"))
source(file.path("r_scripts", "lib", "duckdb", "db_connect.R"))
source(file.path(
  "r_scripts", "lib", "clean_data", "clean_subtitles", "clean_subtitles.R"
))
source(file.path(
  "r_scripts", "lib", "clean_data", "clean_subtitles", "punctuation_client.R"
))
source(file.path(
  "r_scripts", "lib", "clean_data", "clean_subtitles", "subtitle_units.R"
))
source(file.path("r_scripts", "lib", "duckdb", "subtitle_sentence_schema.R"))
source(file.path("r_scripts", "lib", "duckdb", "subtitle_sentence_publish.R"))
source(file.path("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_tracks.R"))
source(file.path("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_database.R"))
source(file.path("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_checkpoints.R"))
source(file.path("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_priority.R"))
source(file.path("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_inference.R"))
source(file.path(
  "r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_reconstruction.R"
))

assert_equal <- function(actual, expected, message) {
  comparison <- all.equal(actual, expected, check.attributes = FALSE)
  if (!isTRUE(comparison)) {
    stop(message, ": ", paste(comparison, collapse = " | "), call. = FALSE)
  }
}

test_root <- tempfile("subtitle-runner-controls-")
db_path <- file.path(test_root, "Data_lakehouse", "talent_lakehouse.duckdb")
dir.create(dirname(db_path), recursive = TRUE)
on.exit(unlink(test_root, recursive = TRUE), add = TRUE)

make_raw_track <- function(video_id) {
  tibble::tibble(
    subtitle_unit_key = paste0(video_id, "-1"),
    video_id = video_id,
    channel_id = "channel-1",
    talent_code = "TST1",
    sequence_number = 1L,
    subtitle_start = "00:00:00.000",
    subtitle_end = "00:00:02.000",
    subtitle_text = paste("hello from", video_id),
    subtitle_language = "en",
    subtitle_track_type = "manual",
    source_file_id = "source-1",
    source_path = paste0("/Original/", video_id, ".csv")
  )
}

video_ids <- c("a-current", "b-new", "c-current", "d-new")
raw_tracks <- lapply(video_ids, make_raw_track)
con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
init_subtitle_sentence_schema(con)
DBI::dbExecute(con, "CREATE SCHEMA IF NOT EXISTS catalog")
DBI::dbWriteTable(
  con,
  DBI::Id(schema = "text", table = "subtitle_units"),
  dplyr::bind_rows(raw_tracks)
)
DBI::dbWriteTable(
  con,
  DBI::Id(schema = "catalog", table = "videos"),
  data.frame(video_id = video_ids, title = video_ids, content_type = "video")
)

build_track_result <- function(raw) {
  blocks <- build_punctuation_blocks(normalize_subtitle_units_for_reconstruction(raw))
  sentences <- sentence_units_from_block(
    blocks,
    paste0(blocks$model_input_text[[1]], "."),
    "fullstop-test"
  )
  list(blocks = blocks, sentences = sentences)
}

for (index in c(1L, 3L)) {
  built <- build_track_result(raw_tracks[[index]])
  publish_subtitle_reconstruction(
    con,
    raw_tracks[[index]],
    built$blocks,
    built$sentences,
    dry_run = FALSE
  )
}
pending_tracks <- list_subtitle_backfill_tracks(
  con,
  pipeline_version = "subtitle_sentence_v2",
  source_scope = "full_track",
  exclude_current = TRUE
)
assert_equal(
  pending_tracks$video_id,
  c("b-new", "d-new"),
  "Initial candidate query did not exclude current tracks"
)
DBI::dbDisconnect(con, shutdown = TRUE)

no_work_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    "--vanilla",
    "r_scripts/run/Subtitle_clean/backfill_subtitle_sentences.R"
  ),
  env = c(
    "TALENT_LOAD_REPO_ENV=false",
    paste0("TALENT_DATALAKE_ROOT=", test_root),
    "SUBTITLE_BACKFILL_DRY_RUN=true",
    "SUBTITLE_BACKFILL_VIDEO_ID=a-current"
  ),
  stdout = FALSE,
  stderr = FALSE
)
assert_equal(no_work_status, 0L, "An empty filtered selection should succeed")

make_complete_checkpoint <- function(raw) {
  built <- build_track_result(raw)
  subtitle_backfill_checkpoint_frame(
    raw,
    built$blocks,
    subtitle_sentence_source_checksum(raw),
    "local-test-run",
    "subtitle_sentence_v2",
    "full_track",
    "complete",
    1L,
    paste0(built$blocks$model_input_text[[1]], "."),
    "fullstop-test"
  )
}

saved <- make_complete_checkpoint(raw_tracks[[4L]])
stale <- make_complete_checkpoint(raw_tracks[[2L]])
stale$source_checksum_sha256 <- "previous-source"
save_subtitle_backfill_checkpoints(saved, subtitle_backfill_checkpoint_path(db_path, "d-new"))
save_subtitle_backfill_checkpoints(stale, subtitle_backfill_checkpoint_path(db_path, "b-new"))
prioritized <- subtitle_backfill_prioritize_resumable_tracks(
  pending_tracks, db_path, "full_track", "subtitle_sentence_v2"
)
assert_equal(prioritized$video_id, c("d-new", "b-new"), "Matching checkpoints should go first")
assert_equal(
  subtitle_backfill_prioritize_resumable_tracks(
    pending_tracks, db_path, "full_track", "new-pipeline"
  )$video_id,
  pending_tracks$video_id,
  "A checkpoint for a different pipeline should not change discovery order"
)
dry_run <- system2(
  file.path(R.home("bin"), "Rscript"),
  c("--vanilla", "r_scripts/run/Subtitle_clean/backfill_subtitle_sentences.R"),
  env = c(
    "TALENT_LOAD_REPO_ENV=false",
    paste0("TALENT_DATALAKE_ROOT=", test_root),
    "SUBTITLE_BACKFILL_DRY_RUN=true",
    "SUBTITLE_BACKFILL_MAX_VIDEOS=1"
  ),
  stdout = TRUE,
  stderr = TRUE
)
stopifnot(
  is.null(attr(dry_run, "status")),
  any(grepl("d-new", dry_run, fixed = TRUE)),
  !any(grepl("b-new", dry_run, fixed = TRUE))
)

runner_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    "--vanilla",
    "r_scripts/run/Subtitle_clean/backfill_subtitle_sentences.R"
  ),
  env = c(
    "TALENT_LOAD_REPO_ENV=false",
    paste0("TALENT_DATALAKE_ROOT=", test_root),
    "SUBTITLE_BACKFILL_DRY_RUN=false",
    "SUBTITLE_BACKFILL_MAX_VIDEOS=0",
    "SUBTITLE_BACKFILL_MAX_NEW_VIDEOS=1",
    "SUBTITLE_SPEAKER_TURNS_ENABLED=false",
    "SUBTITLE_PUNCTUATION_URL=https://example.com/v1/punctuate"
  ),
  stdout = FALSE,
  stderr = FALSE
)
assert_equal(runner_status, 0L, "Controlled runner failed")

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
published <- DBI::dbGetQuery(
  con,
  paste(
    "SELECT video_id FROM text.subtitle_sentence_units",
    "WHERE video_id IN ('b-new', 'd-new') ORDER BY video_id"
  )
)$video_id
summary <- DBI::dbGetQuery(
  con,
  paste(
    "SELECT error_summary FROM ops.pipeline_runs",
    "WHERE pipeline_name = 'subtitle_sentence_backfill'",
    "ORDER BY started_at DESC LIMIT 1"
  )
)$error_summary[[1]]
attempts <- DBI::dbGetQuery(
  con,
  paste(
    "SELECT candidate_position, video_id, status, sentences, blocks,",
    "requested_blocks, reused_blocks, publication_pipeline_run_id, error_summary",
    "FROM ops.subtitle_backfill_attempts ORDER BY candidate_position"
  )
)
DBI::dbDisconnect(con, shutdown = TRUE)

assert_equal(published, "d-new", "--max-new-videos did not stop after the resumable video")
stopifnot(
  nrow(attempts) == 1L,
  attempts$candidate_position[[1]] == 1L,
  attempts$video_id[[1]] == "d-new",
  attempts$status[[1]] == "published",
  attempts$sentences[[1]] == 1L,
  attempts$blocks[[1]] == 1L,
  attempts$requested_blocks[[1]] == 0L,
  attempts$reused_blocks[[1]] == 1L,
  !is.na(attempts$publication_pipeline_run_id[[1]]),
  is.na(attempts$error_summary[[1]])
)
if (!grepl(
  "backlog_at_start=2; batch_limit=1; attempted=1; completed=1; skipped_current=0",
  summary,
  fixed = TRUE
)) {
  stop("Filtered candidate accounting was incorrect: ", summary, call. = FALSE)
}

upsert_subtitle_backfill_checkpoint(db_path, make_complete_checkpoint(raw_tracks[[2L]]))
con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
db_only <- list_subtitle_backfill_tracks(con, video_id = "b-new", exclude_current = TRUE)
DBI::dbDisconnect(con, shutdown = TRUE)
stopifnot(identical(db_only$has_database_checkpoint, TRUE))

local({
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
  DBI::dbAppendTable(con, DBI::Id(schema = "text", table = "subtitle_units"), make_raw_track("e-new"))
  DBI::dbDisconnect(con, shutdown = TRUE)
  unlink(subtitle_backfill_checkpoint_path(db_path, "b-new"))

  withr::local_envvar(c(
    TALENT_DATALAKE_ROOT = test_root,
    TALENT_LOAD_REPO_ENV = "false",
    SUBTITLE_BACKFILL_DRY_RUN = "false",
    SUBTITLE_BACKFILL_STOP_AT_2PM_ET = "true",
    SUBTITLE_BACKFILL_MAX_RUNTIME_SEC = "0",
    SUBTITLE_BACKFILL_MAX_NEW_VIDEOS = "0",
    SUBTITLE_BACKFILL_SPEAKER_TURNS_ENABLED = "false"
  ))
  runner <- new.env()
  code <- parse("r_scripts/run/Subtitle_clean/backfill_subtitle_sentences.R")
  eval(code[seq_len(length(code) - 2L)], runner)
  past_cutoff <- TRUE
  inference_started <- FALSE
  worker_closed <- FALSE
  runner$subtitle_backfill_track_start_cutoff_reached <- function(cutoff) past_cutoff
  runner$ensure_inference_machine <- function(...) inference_started <<- TRUE
  runner$subtitle_backfill_gpu_enabled <- function(...) TRUE
  runner$subtitle_backfill_gpu_worker <- function(...) {
    list(
      take = function(index, track) {
        stopifnot(index == 1L, identical(track$video_id[[1]], "b-new"))
        past_cutoff <<- TRUE
        list(requested_blocks = 0L, reused_blocks = 1L)
      },
      submit = function(...) stop("Prefetch started after cutoff."),
      close = function() worker_closed <<- TRUE
    )
  }
  stopifnot(runner$run_backfill() == 0L, !inference_started)
  past_cutoff <- FALSE
  stopifnot(runner$run_backfill() == 0L, inference_started, worker_closed)

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  latest <- DBI::dbGetQuery(con, paste(
    "SELECT pipeline_run_id, status, error_summary FROM ops.pipeline_runs",
    "WHERE pipeline_name = 'subtitle_sentence_backfill' ORDER BY started_at DESC LIMIT 1"
  ))
  attempts <- DBI::dbGetQuery(
    con,
    "SELECT video_id, status FROM ops.subtitle_backfill_attempts WHERE batch_pipeline_run_id = ?",
    params = list(latest$pipeline_run_id[[1]])
  )
  stopifnot(
    identical(latest$status, "completed"),
    grepl("track_start_cutoff_reached=true", latest$error_summary, fixed = TRUE),
    identical(attempts$video_id, "b-new"),
    identical(attempts$status, "published")
  )
})

local({
  withr::local_envvar(c(
    TALENT_DATALAKE_ROOT = test_root, TALENT_LOAD_REPO_ENV = "false",
    SUBTITLE_BACKFILL_DRY_RUN = "false", SUBTITLE_SPEAKER_TURNS_ENABLED = "false"
  ))
  ids <- c("e-new", "f-new", "g-new")
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
  DBI::dbAppendTable(
    con, DBI::Id(schema = "text", table = "subtitle_units"),
    dplyr::bind_rows(lapply(ids[-1], make_raw_track))
  )
  DBI::dbDisconnect(con, shutdown = TRUE)
  runner <- new.env()
  code <- parse("r_scripts/run/Subtitle_clean/backfill_subtitle_sentences.R")
  eval(code[seq_len(length(code) - 2L)], runner)
  runner$ensure_inference_machine <- function(...) NULL
  runner$subtitle_backfill_gpu_enabled <- function(...) TRUE
  runner$subtitle_backfill_gpu_worker <- function(...) {
    list(
      submit = function(...) NULL, healthy = function() TRUE, close = function() NULL,
      take = function(index, track) {
        id <- track$video_id[[1]]
        if (id == "f-new") stop("Synthetic track failure")
        save_subtitle_backfill_checkpoints(
          make_complete_checkpoint(make_raw_track(id)),
          subtitle_backfill_checkpoint_path(db_path, id)
        )
        list(requested_blocks = 0L, reused_blocks = 1L)
      }
    )
  }
  stopifnot(
    runner$run_backfill() == 10L,
    "SuccessExitStatus=10" %in% readLines("config/systemd/sun-data-subtitle-backfill.service"),
    subtitle_backfill_exit_status(1L, 1L, TRUE) == 1L
  )
  # Only the failed video should be selected on retry.
  stopifnot(runner$run_backfill() == 1L)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  attempts <- DBI::dbGetQuery(con, paste(
    "SELECT a.video_id, a.status, r.status AS batch_status FROM ops.subtitle_backfill_attempts a",
    "JOIN ops.pipeline_runs r ON r.pipeline_run_id = a.batch_pipeline_run_id",
    "WHERE a.video_id IN ('e-new', 'f-new', 'g-new') ORDER BY r.started_at, a.candidate_position"
  ))
  stopifnot(
    identical(attempts$video_id, c(ids, "f-new")),
    identical(attempts$status, c("published", "failed", "published", "failed")),
    all(attempts$batch_status == "failed")
  )
})

# Exercise the scheduled retry policy without a live GPU or wall-clock waits.
local({
  withr::local_envvar(c(
    SUBTITLE_BACKFILL_TWO_GPU = "true", SUBTITLE_BACKFILL_STOP_AT_2PM_ET = "true",
    COLLECTION_ACTIVE_MARKER = tempfile(), SUBTITLE_BACKFILL_STOP_REQUEST = tempfile()
  ))
  source("r_scripts/lib/subtitle_backfill/subtitle_backfill_runtime.R", local = TRUE)
  source("r_scripts/lib/subtitle_backfill/subtitle_backfill_recovery.R", local = TRUE)
  subtitle_backfill_cutoff_et <- function() Sys.time() + 3600
  count <- 0L
  run <- function() {
    count <<- count + 1L
    if (count == 1L) subtitle_gpu_start(stop("Timed out waiting for inference API: test"))
    if (count == 2L) subtitle_gpu_outage("Lost GPU", TRUE)
    0L
  }
  stopifnot(subtitle_gpu_recover(run, c(0L, 0L)) == 0L, count == 3L)
  outage <- function() {
    count <<- count + 1L
    subtitle_gpu_outage("Lost GPU", TRUE)
  }
  stopifnot(subtitle_gpu_recover(outage, c(0L, 0L)) == 10L, count == 6L)
  subtitle_backfill_cutoff_et <- function() Sys.time() + 30
  stopifnot(subtitle_gpu_recover(outage) == 10L, count == 7L)
  stopped <- tryCatch(
    subtitle_gpu_recover(outage, c(2L), function(...) file.create(Sys.getenv("SUBTITLE_BACKFILL_STOP_REQUEST"))),
    subtitle_backfill_stop_requested = identity
  )
  stopifnot(inherits(stopped, "subtitle_backfill_stop_requested"), count == 8L)
  unlink(Sys.getenv("SUBTITLE_BACKFILL_STOP_REQUEST"))
  file.create(Sys.getenv("COLLECTION_ACTIVE_MARKER"))
  blocked <- tryCatch(subtitle_gpu_recover(run), error = identity)
  stopifnot(inherits(blocked, "error"), count == 8L)
})
cat("subtitle backfill runner control tests passed\n")
