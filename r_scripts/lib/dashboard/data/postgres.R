# Match the ingestion repository's local peer-authenticated reader.
dash_data_postgres_reader <- function() {
  if (!requireNamespace("RPostgres", quietly = TRUE)) {
    stop("Install RPostgres to use the PostgreSQL dashboard reader.", call. = FALSE)
  }

  socket <- Sys.getenv("SDA_DASHBOARD_PG_SOCKET", "/var/run/postgresql")
  peer <- Sys.getenv("SDA_DASHBOARD_SOCKET_OWNER", "postgres")
  if (!startsWith(socket, "/") || !nzchar(peer)) stop("Invalid dashboard socket settings")
  con <- DBI::dbConnect(
    RPostgres::Postgres(),
    bigint = "numeric",
    host = socket,
    port = 5432L,
    dbname = "talent_lakehouse",
    user = "sda_reader",
    requirepeer = peer,
    connect_timeout = "5",
    options = "-c default_transaction_read_only=on",
    timezone = "UTC"
  )
  ready <- FALSE
  on.exit(if (!ready) DBI::dbDisconnect(con), add = TRUE)
  status <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT current_user = 'sda_reader'",
      "AND session_user = 'sda_reader'",
      "AND current_database() = 'talent_lakehouse'",
      "AND current_setting('transaction_read_only') = 'on' AS ready"
    )
  )
  if (!isTRUE(status$ready)) {
    stop("PostgreSQL dashboard reader identity or read-only check failed.", call. = FALSE)
  }
  ready <- TRUE
  con
}

dash_data_postgres_catalog <- function() {
  con <- dash_data_postgres_reader()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  dash_data_talent_catalog(con)
}

dash_data_creator_catalog <- function(database_path, backend) {
  if (backend == "postgres") return(dash_data_postgres_catalog())
  dashboard_unified_talent_catalog(database_path)
}

dash_data_postgres_snapshots <- function(talent_code, scope, start_date, end_date) {
  con <- dash_data_postgres_reader()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ")
    active <- dashboard_select_unified_talent(con, talent_code)
    if (!identical(active$talent_code[[1]], talent_code)) {
      stop("The selected talent code is no longer active.", call. = FALSE)
    }
    dashboard_snapshot_files(con, talent_code, scope, start_date, end_date)
  })
}


# Capture the deployment setting once. Do not resolve a file for PostgreSQL.
dashboard_client_backend <- function(override = NULL) {
  backend <- Sys.getenv("SDA_DASHBOARD_BACKEND", "duckdb")
  if (!is.null(override)) backend <- Sys.getenv(override, backend)
  if (!backend %in% c("postgres", "duckdb")) stop("Invalid dashboard backend")
  backend
}

dashboard_client_database <- function(backend = dashboard_client_backend()) {
  if (backend == "postgres") return(structure("PostgreSQL", class = "dashboard_postgres"))
  dashboard_resolve_database_path()
}

# Probe the indexed day before joining wide rows. The caller holds the same
# repeatable-read snapshot for the probe, fallback and title classifications.
dashboard_postgres_latest <- function(con, query, source_table, params, bounds) {
  order_by <- 'ORDER BY "Video ID" COLLATE "C"'
  if (is.null(source_table)) {
    # Probe the latest eligible day without materializing the wide history.
    return(lakehouse_bound_query(
      con,
      paste(
        query, "AND d.snapshot_date = (SELECT MAX(date) FROM (", query, ") AS eligible)",
        'ORDER BY d.video_id COLLATE "C", d.viewer_age, d.viewer_gender'
      ),
      params = c(params, params)
    ))
  } else {
    source_table <- match.arg(source_table, c(
      "clean.video_analytics_snapshots", "clean.video_monetary_snapshots"
    ))
    day <- paste("SELECT MAX(snapshot_date) FROM", source_table, "WHERE talent_code = ?", bounds)
    rows <- lakehouse_bound_query(
      con,
      paste("SELECT * FROM (", query, "AND snapshot_date = (", day, ")) AS latest", order_by),
      params = c(params, params)
    )
    if (nrow(rows)) return(rows)
  }

  # An orphan-only day must not hide an earlier eligible snapshot.
  lakehouse_bound_query(
    con,
    paste(
      "WITH eligible AS (", query, ") SELECT * FROM eligible",
      "WHERE date = (SELECT MAX(date) FROM eligible)", order_by
    ),
    params = params
  )
}
