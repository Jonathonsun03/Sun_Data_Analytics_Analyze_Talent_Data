# Read only the two versioned status files. Published data remains in DuckDB.
pipeline_steps <- c(
  auth = "Authorization", catalog = "Catalog", analytics = "Analytics",
  subtitles = "Subtitles", chat = "Chat"
)

pipeline_services <- c(
  catalog = "Discovery", metadata = "Catalog publication", collection = "Collection",
  postgres = "PostgreSQL", viewers = "Viewers", dashboard = "Dashboard",
  handoff = "GPU handoff"
)

pipeline_time <- function(value) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) return("—")
  format(as.POSIXct(value, origin = "1970-01-01"), "%b %d, %H:%M:%S %Z",
         tz = "America/New_York")
}

pipeline_elapsed <- function(start, end) {
  if (length(start) != 1L || length(end) != 1L || end < start) return("—")
  seconds <- floor(end - start)
  if (seconds < 60) return(paste(seconds, "sec"))
  if (seconds < 3600) return(paste(seconds %/% 60, "min"))
  sprintf("%dh %02dm", seconds %/% 3600, (seconds %% 3600) %/% 60)
}

pipeline_read <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch({
    data <- jsonlite::read_json(path, simplifyVector = FALSE)
    if (isTRUE(data$version == 1) && is.numeric(data$updated)) data else NULL
  }, error = function(e) NULL)
}

pipeline_recovery <- function(state, reason, retry) {
  if (state == "Blocked") return("Reconnect this YouTube account.")
  if (state == "Cached") return("Known videos remain eligible. Check the next discovery run.")
  if (state == "Retrying") return(paste("Automatic retry after", pipeline_time(retry)))
  if (state == "Interrupted") return("Check the collector service and its last stage.")
  if (grepl("disabled", reason)) return("Review the talent’s retrieval settings.")
  if (grepl("throttle|cooldown|quota", reason, ignore.case = TRUE)) {
    return("Automatic deferral. Check the next incremental run.")
  }
  if (state == "Deferred") return("Check catalog availability on the next run.")
  if (state == "Failed") return("Review this stage in the service journal.")
  if (state == "Partial") return("Review missing records in Health Checks and Pipeline Activity.")
  ""
}

pipeline_channel <- function(cid, data, live, now) {
  channel <- data$channels[[cid]]
  rows <- lapply(names(pipeline_steps), function(key) {
    item <- channel$stages[[key]]
    state <- if (is.null(item$state)) {
      if (live) "Pending" else "No report"
    } else item$state
    active <- state %in% c("Running", "Retrying")
    if (active && !live) state <- "Interrupted"
    reason <- if (is.null(item$reason)) "" else item$reason
    data.frame(
      id = cid, talent = channel$name, stage = key, state = state,
      worker = if (is.null(channel$worker)) NA_integer_ else channel$worker,
      count = if (is.null(item$count)) NA_real_ else item$count,
      failed = if (is.null(item$failed)) 0 else item$failed,
      elapsed = pipeline_elapsed(item$start, if (live && active) now else item$updated),
      success = pipeline_time(data$success[[cid]][[key]]),
      reason = reason, action = pipeline_recovery(state, reason, item$retry)
    )
  })
  do.call(rbind, rows)
}

pipeline_snapshot <- function(folder, now = as.numeric(Sys.time())) {
  host <- pipeline_read(file.path(folder, "talent-host.json"))
  data <- pipeline_read(file.path(folder, "talent-collection.json"))
  run <- host$stages$nightly
  stale <- is.null(host) || now - host$updated > 120 || now - host$updated < -60
  live <- !stale && identical(run$state, "Running")
  matched <- isTRUE(data$start >= run$start) &&
    (live || isTRUE(data$start <= run$end) || identical(run$state, "Running"))
  rows <- if (matched && length(data$channels)) {
    do.call(rbind, lapply(names(data$channels), pipeline_channel, data, live, now))
  } else data.frame()
  warnings <- rows$state %in% c("Partial", "Blocked", "Failed", "Cached", "Deferred",
                               "Retrying", "Interrupted", "No report")
  state <- if (is.null(run$state)) "Unavailable" else run$state
  if (stale && !is.null(host)) state <- "Status stale"
  # A successful writer can still have received only a subset of the roster.
  missing_analytics <- any(rows$stage == "analytics" & rows$state == "Failed")
  partial <- identical(data$collection$state, "Partial") || missing_analytics
  if (state == "Completed" && matched && partial) {
    state <- "Partial"
    host$stages$collection$state <- "Partial"
  }
  if (state == "Completed") {
    state <- if (!nrow(rows)) "Stages unverified" else if (any(warnings) ||
      isTRUE(data$malformed > 0) || identical(host$stages$handoff$state, "Failed")) {
      "With warnings"
    } else "Completed"
  }
  list(
    host = host, state = state, rows = rows, live = live, stale = stale,
    malformed = if (matched) data$malformed else NULL,
    warnings = rows[warnings, , drop = FALSE],
    elapsed = pipeline_elapsed(run$start, if (live) now else run$end)
  )
}
