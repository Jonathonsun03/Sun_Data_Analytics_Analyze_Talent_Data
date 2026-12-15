# This module is loaded only by the viewer batch entrypoint.
viewer_pg_writer <- function() {
  pg <- DBI::dbConnect(
    RPostgres::Postgres(), host = "/var/run/postgresql", port = 5432L,
    user = "sda_writer", dbname = "talent_lakehouse", requirepeer = "postgres",
    connect_timeout = "5", timezone = "UTC"
  )
  ready <- FALSE
  on.exit(if (!ready) DBI::dbDisconnect(pg), add = TRUE)
  status <- DBI::dbGetQuery(pg, paste(
    "SELECT current_user = 'sda_writer' AND session_user = 'sda_writer'",
    "AND current_database() = 'talent_lakehouse' AS ok"
  ))
  if (!isTRUE(status$ok)) stop("Unexpected viewer publisher account")
  ready <- TRUE
  pg
}

viewer_pg_copy <- function(pg, duck, table, paused, run_id) {
  id <- DBI::Id(schema = "analysis", table = table)
  name <- as.character(DBI::dbQuoteIdentifier(pg, id))
  scoped <- table %in% c("viewer_video_activity", "viewer_profiles")
  where <- ""
  if (scoped && length(paused)) {
    codes <- paste(DBI::dbQuoteString(pg, paused), collapse = ", ")
    where <- paste0(" WHERE talent_code NOT IN (", codes, ")")
  }
  DBI::dbExecute(pg, paste0("DELETE FROM ", name, where))
  projection <- "*"
  if (!scoped) {
    # Quote each element and escape backslashes and double quotes for PG arrays.
    arrays <- c("talent_codes", "public_subscribed_talent_codes")
    fields <- sprintf(
      paste(
        "('{' || array_to_string(list_transform(%s, x -> chr(34) ||",
        "replace(replace(x, chr(92), chr(92) || chr(92)), chr(34), chr(92) || chr(34))",
        "|| chr(34)), ',') || '}') AS %s"
      ),
      arrays, arrays
    )
    projection <- paste0("* REPLACE (", paste(fields, collapse = ", "), ")")
  }
  sql <- paste("SELECT", projection, "FROM", name, "WHERE pipeline_run_id = ?")
  cursor <- DBI::dbSendQuery(duck, sql, params = list(run_id))
  on.exit(DBI::dbClearResult(cursor), add = TRUE)
  repeat {
    rows <- DBI::dbFetch(cursor, n = 50000)
    if (!nrow(rows)) break
    viewer_pg_check_pauses(paused)
    DBI::dbAppendTable(pg, id, rows, copy = TRUE)
  }
}

viewer_pg_publish <- function(pg, duck, result, paused) {
  if (result$source_summary$viewer_video_rows[[1]] < 1) stop("Empty viewer input")
  run <- DBI::dbGetQuery(duck, "SELECT * FROM ops.pipeline_runs WHERE pipeline_run_id = ?",
                         params = list(result$pipeline_run_id))
  stopifnot(nrow(run) == 1L, identical(run$status, "completed"))
  DBI::dbAppendTable(pg, DBI::Id(schema = "ops", table = "pipeline_runs"), run)
  for (table in c("viewer_video_activity", "viewer_profiles",
                  "global_viewer_profiles", "company_viewer_profiles")) {
    viewer_pg_check_pauses(paused)
    viewer_pg_copy(pg, duck, table, paused, result$pipeline_run_id)
    counts <- result$row_counts
    expected <- counts$rows[counts$relation == table]
    actual <- DBI::dbGetQuery(pg, paste0("SELECT count(*) AS n FROM analysis.", table))
    if (!isTRUE(actual$n == expected)) stop("Viewer count mismatch for ", table)
    message("Verified ", table, " inside transaction")
  }
  viewer_pg_check_pauses(paused)
}

viewer_pg_counts <- function(pg) {
  DBI::dbGetQuery(pg, paste(
    "SELECT (SELECT count(*) FROM analysis.viewer_video_activity) AS activity,",
    "(SELECT count(*) FROM analysis.viewer_profiles) AS profiles,",
    "(SELECT count(*) FROM analysis.global_viewer_profiles) AS global_profiles,",
    "(SELECT count(*) FROM analysis.company_viewer_profiles) AS company_profiles"
  ))
}
