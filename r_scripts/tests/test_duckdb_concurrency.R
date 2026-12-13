# Real independent R processes, private temporary database, no service required.
source("r_scripts/lib/duckdb/db_connect.R")
source("r_scripts/lib/subtitle_backfill/subtitle_backfill_access.R")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 2L) {
  db <- args[[1]]
  expected <- args[[2]]
  reader <- tryCatch(dashboard_connect_reader(db), error = base::identity)
  if (expected == "busy") {
    stopifnot(inherits(reader, "error"), duckdb_lock_conflict(reader))
  } else {
    stopifnot(DBI::dbGetQuery(reader, "SELECT count(*) AS n FROM sample")$n == 1)
    DBI::dbDisconnect(reader, shutdown = TRUE)
  }
  quit(status = 0)
}

check_reader <- function(db, expected) {
  result <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "r_scripts/tests/test_duckdb_concurrency.R", shQuote(db), expected),
    timeout = 30
  )
  stopifnot(result == 0)
}

local({
  db <- tempfile(fileext = ".duckdb")
  access <- function(read_only, operation) {
    subtitle_backfill_with_connection(
      db, operation, read_only, marker_path = tempfile(),
      connection_attempts = 2L, retry_delay_sec = 0, honor_stop = FALSE
    )
  }
  calls <- 0L
  error <- tryCatch(access(FALSE, function(con) {
    calls <<- calls + 1L
    DBI::dbExecute(con, "CREATE TABLE sample AS SELECT 1 AS id")
    check_reader(db, "busy")
    # A callback can fail after committing. It must never run twice.
    stop("Conflicting lock after publication")
  }), error = base::identity)
  stopifnot(calls == 1L, conditionMessage(error) == "Conflicting lock after publication")
  check_reader(db, "available")
  access(TRUE, function(con) check_reader(db, "available"))
  access(FALSE, function(con) stopifnot(DBI::dbIsValid(con)))
})
cat("Independent reader, writer and cleanup checks passed\n")
