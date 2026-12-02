# Small, token-scoped snapshots on the existing shared control mount.

subtitle_backfill_progress_track <- function(active_path, run_id, track, slot) {
  stopifnot(slot %in% c("fullstop", "main"))
  token <- if (file.exists(active_path)) readLines(active_path, n = 1L, warn = FALSE)
  if (length(token) != 1L || !nzchar(token)) return(function(...) invisible(NULL))
  directory <- dirname(active_path)
  path <- file.path(directory, paste0("stage-", slot, ".json"))
  previous_stage <- NULL
  written_at <- -Inf
  warned <- FALSE

  function(stage, done = NULL, total = NULL) {
    elapsed <- proc.time()[["elapsed"]]
    if (identical(stage, previous_stage) && elapsed - written_at < 3 &&
        (is.null(total) || !identical(done, total))) return(invisible(NULL))
    temporary <- tempfile(".stage-", tmpdir = directory)
    on.exit(unlink(temporary), add = TRUE)
    written_at <<- elapsed
    previous_stage <<- stage
    tryCatch({
      jsonlite::write_json(list(
        token = token,
        run_id = run_id,
        video_id = track$video_id[[1L]],
        title = track$title[[1L]],
        language = track$subtitle_language[[1L]],
        track_type = track$subtitle_track_type[[1L]],
        stage = stage, done = done, total = total
      ), temporary, auto_unbox = TRUE, na = "null")
      if (!suppressWarnings(file.rename(temporary, path))) stop("Could not replace stage file.")
    }, error = function(error) {
      if (!warned) message("Transcript progress could not be reported: ", conditionMessage(error))
      warned <<- TRUE
    })
    invisible(NULL)
  }
}

subtitle_backfill_live_progress <- function(active_path) {
  if (!file.exists(active_path)) return(list())
  token <- readLines(active_path, n = 1L, warn = FALSE)
  if (length(token) != 1L) return(list())
  rows <- lapply(c("main", "fullstop"), function(slot) {
    path <- file.path(dirname(active_path), paste0("stage-", slot, ".json"))
    if (!file.exists(path)) return(NULL)
    snapshot <- tryCatch(jsonlite::read_json(path), error = function(error) NULL)
    if (is.null(snapshot) || !identical(snapshot$token, token)) return(NULL)
    snapshot
  })
  Filter(Negate(is.null), rows)
}
