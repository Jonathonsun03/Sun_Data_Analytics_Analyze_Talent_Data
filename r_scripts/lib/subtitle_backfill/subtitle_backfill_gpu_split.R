# One punctuation worker and one speaker/publication owner per scheduled batch.

subtitle_backfill_gpu_enabled <- function(config, pilot) {
  enabled <- subtitle_backfill_env_bool("SUBTITLE_BACKFILL_TWO_GPU")
  if (enabled && (!is.null(pilot) || config$force || config$dry_run ||
                  !config$speaker_turns_enabled ||
                  !subtitle_backfill_env_bool("SUBTITLE_BACKFILL_MARKERS_MANAGED"))) {
    stop("Two-GPU backfill requires the standard execute wrapper and speaker inference.", call. = FALSE)
  }
  enabled
}

subtitle_backfill_gpu_worker <- function(config, run_id) {
  machine <- inference_machine_config()
  target <- paste0(machine$container_user, "@", machine$container_host)
  workspace <- tempfile("subtitle-gpu-")
  dir.create(workspace, mode = "0700")
  socket <- file.path(workspace, "ssh")
  cancel <- file.path(workspace, "cancel")
  ssh_options <- c("-S", shQuote(socket), "-o", "BatchMode=yes",
                   "-o", "StrictHostKeyChecking=yes", "-o", "ConnectTimeout=6")
  endpoint <- "http://127.0.0.1:18001/v1/punctuate"
  job <- NULL
  job_index <- NULL

  close <- function() {
    if (!is.null(job)) {
      file.create(cancel)
      parallel::mccollect(job)
    }
    if (file.exists(socket)) {
      system2("ssh", c(ssh_options, "-O", "exit", target),
              stdout = FALSE, stderr = FALSE, timeout = 10)
    }
    unlink(workspace, recursive = TRUE)
  }
  connected <- FALSE
  on.exit(if (!connected) close(), add = TRUE)
  status <- system2("ssh", c(
    ssh_options, "-fNT", "-M", "-o", "ExitOnForwardFailure=yes",
    "-L", "127.0.0.1:18001:127.0.0.1:18001", target
  ), timeout = 15)
  if (!identical(status, 0L)) stop("Could not open the FullStop GPU tunnel.", call. = FALSE)
  health <- httr::GET(sub("/v1/punctuate$", "/health", endpoint), httr::timeout(10))
  httr::stop_for_status(health)
  if (!grepl("GTX 1060", httr::content(health)$device, fixed = TRUE)) {
    stop("The dedicated FullStop worker must report the GTX 1060.", call. = FALSE)
  }
  connected <- TRUE

  submit <- function(index, track, cutoff = NULL) {
    stopifnot(is.null(job))
    notify <- subtitle_backfill_progress_track(config$active_marker_path, run_id, track, "fullstop")
    notify("loading_fullstop")
    # Load DuckDB input before forking. Only the parent owns a database connection.
    input <- tryCatch(subtitle_backfill_read_track(track, config), error = identity)
    if (subtitle_backfill_track_start_cutoff_reached(cutoff)) {
      notify("stopped")
      return(invisible(NULL))
    }
    job_index <<- index
    job <<- parallel::mcparallel(tryCatch({
      if (inherits(input, "error")) stop(input)
      if (input$is_current) {
        notify("current")
        list(current = TRUE)
      } else {
      raw <- input$raw_units
      blocks <- subtitle_backfill_build_blocks(raw, track, config)
      if (!nrow(blocks)) stop("No punctuation blocks were produced.", call. = FALSE)
      context <- subtitle_backfill_reconstruction_context(
        raw, run_id, config$pipeline_version, config$source_scope
      )
      checkpoints <- subtitle_backfill_load_checkpoint_state(
        config$db_path, context, input$checkpoints
      )
      result <- subtitle_backfill_infer_blocks(
        raw_units = raw, blocks = blocks, context = context, checkpoint_state = checkpoints,
        punctuation_url = endpoint, timeout_sec = min(30, config$timeout_sec),
        max_attempts = config$max_attempts, request_pause_sec = config$request_pause_sec,
        retry_failed = config$retry_failed, force = FALSE,
        punctuate_fn = subtitle_backfill_gpu_punctuate,
        stop_requested_fn = function() {
          talent_assert_processing(track$talent_code[[1L]])
          file.exists(cancel) || subtitle_backfill_stop_requested(config$stop_request_path)
        },
        on_progress = function(done, total) notify("punctuating", done, total)
      )
      notify("awaiting_speakers", nrow(blocks), nrow(blocks))
      list(requested_blocks = result$requested_blocks, reused_blocks = result$reused_blocks)
      }
    }, error = function(error) {
      notify(if (inherits(error, "subtitle_backfill_stop_requested")) "stopped" else "failed")
      list(error = error)
    }), silent = TRUE)
    invisible(NULL)
  }

  take <- function(index, track) {
    if (is.null(job)) submit(index, track)
    stopifnot(identical(job_index, index))
    collected <- parallel::mccollect(job)
    job <<- NULL
    job_index <<- NULL
    result <- if (length(collected)) collected[[1L]]
    if (!is.list(result)) {
      result <- list(error = simpleError("The FullStop worker exited before returning its result."))
    }
    result
  }
  healthy <- function() subtitle_backfill_gpu_healthy(machine$api_url, endpoint)
  list(submit = submit, take = take, close = close, healthy = healthy)
}

# Probe only after a failed track. Never wake, reserve or change models here.
subtitle_backfill_gpu_healthy <- function(api_url, endpoint) {
  tryCatch({
    if (!isTRUE(inference_machine_api_ready(api_url))) return(FALSE)
    response <- httr::GET(sub("/v1/punctuate$", "/health", endpoint), httr::timeout(5))
    httr::stop_for_status(response)
    isTRUE(grepl("GTX 1060", httr::content(response)$device, fixed = TRUE))
  }, error = function(error) FALSE)
}

subtitle_backfill_gpu_punctuate <- function(text, url, timeout_sec, ...) {
  response <- httr::POST(url, httr::timeout(timeout_sec), encode = "json",
                        body = list(text = trimws(text)))
  httr::stop_for_status(response)
  parsed <- parse_punctuation_response(httr::content(response, as = "text", encoding = "UTF-8"))
  if (!identical(parsed$model, "oliverguhr/fullstop-punctuation-multilang-large")) {
    stop("Dedicated FullStop worker returned an unexpected model.", call. = FALSE)
  }
  parsed
}

subtitle_backfill_gpu_checkpoint_only <- function(...) {
  stop("Punctuation checkpoint missing after GPU handoff. The track will be retried on a later run.",
       call. = FALSE)
}
