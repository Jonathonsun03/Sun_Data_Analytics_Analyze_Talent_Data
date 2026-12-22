suppressPackageStartupMessages(library(shiny))
source("r_scripts/lib/dashboard/data/pipeline_status.R")
source("r_scripts/lib/dashboard/ui/pipeline_monitor.R")
folder <- tempfile()
dir.create(folder)
check <- function() pipeline_snapshot(folder, 2000)
save_status <- function(file, obj) {
  jsonlite::write_json(obj, file.path(folder, paste0("talent-", file, ".json")), auto_unbox = TRUE)
}
stopifnot(check()$state == "Unavailable")
host <- list(version = 1, updated = 1999, timer = "active",
             stages = list(nightly = list(state = "Running", start = 1000)))
save_status("host", host)
event <- function(state, reason = "") list(state = state, updated = 1800, start = 1700, reason = reason)
stages <- list(auth = event("Complete"), catalog = event("Cached", "network"),
               analytics = event("Complete"), subtitles = event("Running"))
data <- list(version = 1, updated = 1850, start = 1100, success = list(a = list(catalog = 900)),
             channels = list(a = list(name = "A <script>", worker = 2, stages = stages),
                             b = list(name = "B", stages = list(auth = event("Blocked", "invalid_grant")))))
save_status("collection", data)
x <- check()
stopifnot(x$live, nrow(x$rows) == 10, nrow(x$warnings) == 2)
html <- as.character(tagList(pipeline_overview(x), pipeline_matrix(x, "a"),
                             pipeline_details(x, "a"), pipeline_issues(x)))
stopifnot(grepl("Worker 2", html), grepl("Reconnect", html),
          grepl("A &lt;script&gt;", html), grepl(pipeline_time(900), html))
host$stages$nightly <- list(state = "Completed", start = 1000, end = 1950)
save_status("host", host)
stopifnot(check()$state == "With warnings", "Interrupted" %in% check()$rows$state)
data$channels$b$stages$analytics <- event("Failed", "API throttle")
save_status("collection", data)
stopifnot(check()$state == "Partial")
data$channels$b$stages$analytics <- NULL
data$collection <- list(state = "Partial", expected = 2, eligible = 1)
save_status("collection", data)
stopifnot(check()$state == "Partial", check()$host$stages$collection$state == "Partial")
host$stages$nightly$start <- 1900
save_status("host", host)
stopifnot(nrow(check()$rows) == 0, check()$state == "Stages unverified")
host$updated <- 1100
save_status("host", host)
stopifnot(check()$stale)
