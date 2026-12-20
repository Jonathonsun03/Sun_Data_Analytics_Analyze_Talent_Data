# Retry only GPU outages. The wrapper owns the same locks and stop token throughout.
subtitle_gpu_outage <- function(message, published = FALSE) {
  stop(errorCondition(message, class = "subtitle_gpu_outage", published = published))
}

subtitle_gpu_start <- function(operation) {
  tryCatch(operation, error = function(error) {
    reason <- conditionMessage(error)
    if (inherits(error, c("curl_error_couldnt_connect", "curl_error_operation_timedout",
                          "http_502", "http_503", "http_504")) ||
        grepl("^Timed out waiting for (Proxmox SSH:|container SSH:|running inference CT |inference API:)", reason) ||
        reason %in% c("Could not open the FullStop GPU tunnel.", "Wake-on-LAN failed.",
                      "Could not reserve the inference machine for this batch.")) {
      subtitle_gpu_outage(reason)
    }
    stop(error)
  })
}

subtitle_gpu_recover <- function(run, delays = c(300L, 900L), sleep = Sys.sleep) {
  if (!subtitle_backfill_env_bool("SUBTITLE_BACKFILL_TWO_GPU") ||
      !subtitle_backfill_env_bool("SUBTITLE_BACKFILL_STOP_AT_2PM_ET")) {
    return(run())
  }
  cutoff <- subtitle_backfill_cutoff_et()
  stop_path <- subtitle_backfill_stop_request_path()
  published <- FALSE
  for (attempt in seq_len(length(delays) + 1L)) {
    subtitle_backfill_assert_running(stop_path)
    if (file.exists(subtitle_backfill_collection_marker())) {
      stop("Collection marker present. Deferring scheduled GPU work.", call. = FALSE)
    }
    result <- tryCatch(run(), subtitle_gpu_outage = identity)
    if (!inherits(result, "subtitle_gpu_outage")) {
      if (published && result == 1L && !subtitle_backfill_stop_requested(stop_path)) return(10L)
      return(result)
    }
    published <- published || result$published
    message("GPU unavailable: ", conditionMessage(result))
    if (attempt > length(delays) || Sys.time() + delays[[attempt]] >= cutoff) break
    message("Resuming from checkpoints in ", delays[[attempt]], " seconds.")
    for (second in seq_len(delays[[attempt]])) {
      subtitle_backfill_assert_running(stop_path)
      sleep(1)
    }
    if (subtitle_backfill_track_start_cutoff_reached(cutoff)) break
  }
  message("No GPU retries remaining in this processing window.")
  if (published) 10L else 1L
}
