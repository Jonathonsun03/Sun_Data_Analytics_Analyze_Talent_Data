# Read only the sanitized status published by the analytics host.
admin_backup_status <- function(path, now = Sys.time()) {
  data <- tryCatch(jsonlite::read_json(path, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(data$updated)) return(NULL)
  display_time <- function(value) {
    if (!length(value) || value <= 0) return("Unavailable")
    format(as.POSIXct(value, origin = "1970-01-01"), "%b %d, %Y %H:%M %Z",
           tz = "America/New_York")
  }
  state <- data$result
  age <- as.numeric(now) - data$updated
  if (age > 93600 || (identical(state, "Running") && age > 7200)) {
    state <- "Stale status — check the backup job"
  }
  list(
    state = state,
    mode = data$mode,
    updated = display_time(data$updated),
    success = display_time(data$success),
    snapshot = if (is.null(data$snapshot)) "None recorded" else data$snapshot,
    next_run = if (isTRUE(data$next_run > as.numeric(now))) {
      display_time(data$next_run)
    } else {
      "Awaiting timer update"
    },
    restore = if (is.null(data$verified)) "Pending" else data$verified,
    policy = sprintf("%d daily, %d weekly, %d monthly",
                     data$keep$daily, data$keep$weekly, data$keep$monthly),
    retention = if (is.null(data$retention)) "Pending" else data$retention
  )
}
