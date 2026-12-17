# Isolated checkpoint and deadline tests; no production API or lakehouse access.
source("r_scripts/lib/duckdb/db_connect.R")
source("r_scripts/lib/subtitle_backfill/subtitle_backfill_runtime.R")
source("r_scripts/lib/subtitle_backfill/subtitle_backfill_database.R")
source("r_scripts/lib/subtitle_backfill/subtitle_backfill_checkpoints.R")
source("r_scripts/lib/subtitle_backfill/subtitle_backfill_speakers.R")
source("r_scripts/lib/subtitle_backfill/subtitle_speaker_checkpoints.R")

for (example in list(
  c("2026-11-28 17:59:59", "2026-11-28 18:00:00"),
  c("2026-07-28 16:59:59", "2026-07-28 17:00:00")
)) {
  before_cutoff_time <- as.POSIXct(example[[1]], tz = "UTC")
  at_cutoff_time <- as.POSIXct(example[[2]], tz = "UTC")
  cutoff <- subtitle_backfill_cutoff_et(before_cutoff_time)
  stopifnot(
    identical(as.numeric(cutoff), as.numeric(at_cutoff_time)),
    !subtitle_backfill_track_start_cutoff_reached(cutoff, before_cutoff_time),
    subtitle_backfill_track_start_cutoff_reached(cutoff, at_cutoff_time),
    subtitle_backfill_track_start_cutoff_reached(cutoff, at_cutoff_time + 1),
    !subtitle_backfill_track_start_cutoff_reached(NULL, at_cutoff_time)
  )
}

local({
  root <- tempfile("subtitle-resume-")
  dir.create(root)
  on.exit({ unlink(root, recursive = TRUE); subtitle_backfill_start_budget(0) })
  file.create(file.path(root, "run.lock"))
  writeLines(c("test-token", "exit_status=10"), file.path(root, "last.result"))
  status <- subtitle_backfill_control_status(file.path(root, "active"), file.path(root, "stop.request"))
  stopifnot(!status$active, grepl("Some tracks failed", status$message, fixed = TRUE))
  path <- file.path(root, "speaker.rds")
  sentences <- data.frame(
    text = c("A", "B", "C", "D"),
    speaker_turn_id = rep(1L, 4), speaker_change = rep(FALSE, 4)
  )
  identity <- list(source = "checksum", model = "model", prompt = "prompt", sentences = sentences)
  calls <- 0L
  classifier <- function(...) {
    calls <<- calls + 1L
    "same_speaker"
  }
  # Reassigning the caller's function must retain the original classifier.
  wrapped <- function(...) "uncertain"
  wrapped <- subtitle_speaker_cached_classifier(wrapped, file.path(root, "wrapped.rds"), identity)
  stopifnot(identical(wrapped("", "A", "B", "C"), "uncertain"))
  stopped <- tryCatch({
    infer_subtitle_speaker_turns(
      sentences, subtitle_speaker_cached_classifier(classifier, path, identity),
      stop_requested_fn = function() calls == 2L
    )
    FALSE
  }, subtitle_backfill_stop_requested = function(error) TRUE)
  stopifnot(stopped, calls == 2L, length(readRDS(path)$results) == 2L)
  resumed <- infer_subtitle_speaker_turns(
    sentences, subtitle_speaker_cached_classifier(classifier, path, identity)
  )
  stopifnot(calls == 3L, identical(resumed$inferred_speaker_turn_id, rep(1L, 4)))
  # Changing source/model/prompt/text invalidates the saved comparisons.
  for (field in names(identity)) {
    changed <- identity
    changed[[field]] <- paste("changed", field)
    cached <- subtitle_speaker_cached_classifier(classifier, path, changed)
    before <- calls
    cached("", "A", "B", "C")
    stopifnot(calls == before + 1L)
  }
  cached <- subtitle_speaker_cached_classifier(classifier, path, identity, force = TRUE)
  before <- calls
  cached("", "A", "B", "C")
  stopifnot(calls == before + 1L)
  # An unsuccessful call must not become a reusable checkpoint.
  before <- readRDS(path)
  failed <- tryCatch({
    cached <- subtitle_speaker_cached_classifier(function(...) stop("API failure"), path, identity)
    cached("new", "request", "fails", "")
    FALSE
  }, error = function(error) TRUE)
  stopifnot(failed, identical(before, readRDS(path)))

  # Even an identical edge request must not reuse a pre-window checkpoint.
  legacy_path <- file.path(root, "legacy.rds")
  context <- list(source_checksum = "checksum", subtitle_language = "en",
                  subtitle_track_type = "auto", source_scope = "full_track",
                  pipeline_version = "subtitle_sentence_v2")
  model_identity <- list(model = "model", prompt = "prompt")
  legacy_identity <- list(
    source_checksum = context$source_checksum, language = context$subtitle_language,
    track_type = context$subtitle_track_type, scope = context$source_scope,
    pipeline = context$pipeline_version, sentences = sentences, classifier = model_identity
  )
  legacy <- subtitle_speaker_cached_classifier(
    function(...) "speaker_change", paste0(legacy_path, ".speakers.rds"), legacy_identity
  )
  stopifnot(identical(legacy("", "A", "B", "C"), "speaker_change"))
  before <- calls
  current <- subtitle_speaker_resume_classifier(
    classifier, legacy_path, context, sentences, model_identity, force = FALSE
  )
  stopifnot(identical(current("", "A", "B", "C"), "same_speaker"), calls == before + 1L)
  current <- subtitle_speaker_resume_classifier(
    classifier, legacy_path, context, sentences, model_identity, force = FALSE
  )
  stopifnot(identical(current("", "A", "B", "C"), "same_speaker"), calls == before + 1L)

  subtitle_backfill_start_budget(14400)
  remaining <- subtitle_backfill_budget$deadline - proc.time()[["elapsed"]]
  stopifnot(remaining > 14399, remaining <= 14400)
  attempts <- 0L
  deadline_stop <- tryCatch({
    subtitle_speaker_with_retries(
      function() {
        attempts <<- attempts + 1L
        subtitle_backfill_budget$deadline <- 0
        stop(subtitle_speaker_transient_error("temporary failure"))
      },
      sleep_fn = function(...) stop("Should stop before sleeping"),
      stop_requested_fn = function() subtitle_backfill_stop_requested(file.path(root, "stop"))
    )
    FALSE
  }, subtitle_backfill_stop_requested = function(error) {
    grepl("runtime budget", conditionMessage(error))
  })
  stopifnot(deadline_stop, attempts == 1L)

  # A waiting reader honors the same deadline without opening DuckDB.
  isolated <- new.env(parent = environment())
  sys.source("r_scripts/lib/subtitle_backfill/subtitle_backfill_access.R", isolated)
  connects <- 0L
  isolated$duckdb_connect <- function(...) {
    connects <<- connects + 1L
    stop("Conflicting lock")
  }
  isolated$subtitle_backfill_budget$deadline <- 0
  stopped <- tryCatch({
    isolated$subtitle_backfill_with_connection(file.path(root, "db"), identity, TRUE)
    FALSE
  }, subtitle_backfill_stop_requested = function(error) TRUE)
  stopifnot(stopped, connects == 0L)
  isolated$subtitle_backfill_start_budget(0)
  failed <- tryCatch({
    isolated$subtitle_backfill_with_connection(
      file.path(root, "db"), identity, TRUE, connection_attempts = 3L, retry_delay_sec = 0
    )
    FALSE
  }, error = function(error) TRUE)
  stopifnot(failed, connects == 3L)
  # Terminal bookkeeping waits for collection but cannot wait indefinitely.
  marker <- file.path(root, "collection-active")
  file.create(marker)
  failed <- tryCatch({
    subtitle_backfill_access_wait(marker, file.path(root, "stop"), FALSE, 0)
    FALSE
  }, error = function(error) TRUE)
  stopifnot(failed)
})
# Replay a refresh longer than the former one-minute attempt deadline.
local({
  clock <- 0
  isolated <- new.env(parent = environment())
  sys.source("r_scripts/lib/subtitle_backfill/subtitle_backfill_access.R", isolated)
  isolated$proc.time <- function() c(elapsed = clock)
  isolated$Sys.sleep <- function(seconds) clock <<- clock + seconds
  isolated$file.exists <- function(path) clock < 80
  isolated$subtitle_backfill_stop_requested <- function(path) FALSE
  wait <- isolated$subtitle_backfill_access_wait
  stopifnot(wait("marker", "stop", FALSE, 300) == 300, clock == 80)
  clock <- 0
  isolated$subtitle_backfill_stop_requested <- function(path) clock >= 5
  error <- tryCatch(wait("marker", "stop", FALSE, 300), error = identity)
  stopifnot(inherits(error, "error"), clock == 65)

  sys.source("r_scripts/lib/subtitle_backfill/subtitle_backfill_gpu_split.R", isolated)
  isolated$inference_machine_api_ready <- function(url) stop("offline")
  stopifnot(identical(isolated$subtitle_backfill_gpu_healthy("mock", "mock"), FALSE))
})
cat("Subtitle resume and runtime-budget tests passed\n")
