# Short database access windows; no inference or checkpoint work holds a connection.
source(here::here("r_scripts", "lib", "subtitle_backfill", "subtitle_backfill_controls.R"), local = TRUE)

subtitle_backfill_access_wait <- function(marker_path, stop_path, honor_stop, deadline) {
  waiting <- FALSE
  repeat {
    if (subtitle_backfill_stop_requested(stop_path)) {
      if (honor_stop) stop(subtitle_backfill_stop_condition())
      # Never extend a cleanup deadline on a later poll or lock retry.
      deadline <- min(deadline, proc.time()[["elapsed"]] + 60)
    }
    if (!file.exists(marker_path)) return(invisible(deadline))
    if (proc.time()[["elapsed"]] >= deadline) {
      stop("Collection is active; terminal bookkeeping could not acquire a database window.", call. = FALSE)
    }
    if (!waiting) message("DuckDB access deferred by collection marker")
    waiting <- TRUE
    Sys.sleep(1)
  }
}

subtitle_backfill_with_connection <- function(
    db_path, operation, read_only,
    connection_attempts = 61L, retry_delay_sec = 5,
    honor_stop = TRUE, marker_path = NULL, grace_sec = 60) {
  logs <- file.path(dirname(dirname(db_path)), "Logs")
  if (is.null(marker_path)) {
    marker_path <- Sys.getenv("COLLECTION_ACTIVE_MARKER", file.path(logs, "collection-active"))
  }
  stop_path <- Sys.getenv("SUBTITLE_BACKFILL_STOP_REQUEST", file.path(
    logs, "subtitle_sentence_backfill", "control", "stop.request"
  ))
  # Final status writes get a bounded grace period, not a fresh processing budget.
  deadline <- if (honor_stop) Inf else proc.time()[["elapsed"]] + grace_sec
  for (attempt in seq_len(connection_attempts)) {
    deadline <- subtitle_backfill_access_wait(marker_path, stop_path, honor_stop, deadline)
    started <- proc.time()[["elapsed"]]
    con <- tryCatch(
      duckdb_connect(db_path = db_path, read_only = read_only),
      error = base::identity
    )
    if (!inherits(con, "error")) {
      mode <- if (read_only) "read" else "write"
      on.exit({
        DBI::dbDisconnect(con, shutdown = TRUE)
        elapsed <- proc.time()[["elapsed"]] - started
        message(sprintf("DuckDB closed pid=%d mode=%s elapsed=%.3fs", Sys.getpid(), mode, elapsed))
      }, add = TRUE)
      message(sprintf("DuckDB opened pid=%d mode=%s", Sys.getpid(), mode))
      return(operation(con))
    }
    if (!duckdb_lock_conflict(con) ||
        attempt == connection_attempts || proc.time()[["elapsed"]] >= deadline) {
      stop(con)
    }
    message("DuckDB busy; retrying access (", attempt, "/", connection_attempts,
            ") ", duckdb_lock_owner(con))
    if (honor_stop && subtitle_backfill_stop_requested(stop_path)) {
      stop(subtitle_backfill_stop_condition())
    }
    Sys.sleep(retry_delay_sec)
  }
}
