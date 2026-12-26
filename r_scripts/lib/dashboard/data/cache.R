# Optional PostgreSQL publication. Never reuse an unversioned result.
dashboard_has_versions <- function(con) {
  DBI::dbGetQuery(
    con, "SELECT to_regclass('analytics.dashboard_changes') IS NOT NULL AS installed"
  )$installed[[1]]
}

dashboard_summary_current <- function(con, talent_code) {
  if (!dashboard_has_versions(con)) return(FALSE)
  lakehouse_bound_query(
    con,
    paste(
      "SELECT EXISTS (SELECT FROM analytics.dashboard_changes WHERE source_name = 'publication')",
      "AND NOT EXISTS (SELECT FROM analytics.dashboard_changes",
      "WHERE source_name IN ('clean.video_analytics_snapshots', 'paused:' || ?)) AS ready"
    ),
    params = list(talent_code)
  )$ready[[1]]
}

dashboard_revision <- function(database) {
  if (!inherits(database, "dashboard_postgres")) return(NULL)
  con <- dash_data_postgres_reader()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  dashboard_connection_revision(con)
}

dashboard_connection_revision <- function(con) {
  if (!dashboard_has_versions(con)) return(NULL)
  # A capability marker keeps older installations on live Audience reads.
  DBI::dbGetQuery(
    con,
    paste(
      "SELECT source_name, revision::text FROM analytics.dashboard_changes",
      "UNION ALL SELECT 'audience:tracking', '1' WHERE 2 = (",
      " SELECT count(*) FROM pg_catalog.pg_trigger",
      " WHERE tgrelid IN (to_regclass('clean.video_demographics'), to_regclass('clean.video_geography'))",
      " AND tgname = 'dashboard_changed' AND tgenabled IN ('O', 'A')",
      " AND tgfoid = to_regprocedure('analytics.dashboard_changed()'))",
      "ORDER BY 1, 2"
    )
  )
}

# Construct inside the server function. Bound memory to one selection per
# operation and session. Check permissions even when a result is reusable.
dashboard_session_cache <- function(database, revision = dashboard_revision) {
  previous <- NULL
  function(access, codes, filters, compute) {
    if (!isTRUE(access$authorized) || !length(codes) ||
        !all(vapply(codes, dashboard_talent_is_authorized, logical(1), access))) {
      stop("Unauthorized dashboard selection.", call. = FALSE)
    }
    version <- revision(database)
    if (is.null(version)) return(force(compute))
    key <- list(access$allowed_talent_codes, codes, filters, version)
    if (identical(previous$key, key)) return(previous$value)
    value <- force(compute)
    previous <<- list(key = key, value = value)
    value
  }
}

# Start with the catalog that was already read for this session's access check.
dashboard_catalog_refresh <- function(initial, reload) {
  force(initial)
  first <- TRUE
  shiny::reactive({
    shiny::invalidateLater(60000)
    if (first) {
      first <<- FALSE
      return(initial)
    }
    tryCatch(reload(), error = function(e) initial)
  })
}
