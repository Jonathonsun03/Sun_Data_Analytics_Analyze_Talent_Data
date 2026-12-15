duckdb_get_db_path <- function(
    datalake_root = get_datalake_root(),
    filename = "classifications.duckdb"
) {
  file.path(datalake_root, filename)
}

talent_lakehouse_db_path <- function(datalake_root = get_datalake_root()) {
  file.path(
    datalake_root,
    "Data_lakehouse",
    "talent_lakehouse.duckdb"
  )
}

.duckdb_driver_cache <- new.env(parent = emptyenv())

duckdb_connect <- function(
    datalake_root = get_datalake_root(),
    db_path = NULL,
    read_only = FALSE
) {
  if (!requireNamespace("duckdb", quietly = TRUE)) {
    stop("Package `duckdb` is required.")
  }
  if (!requireNamespace("DBI", quietly = TRUE)) {
    stop("Package `DBI` is required.")
  }

  if (is.null(db_path)) {
    db_path <- duckdb_get_db_path(datalake_root = datalake_root)
  }

  pilot <- Sys.getenv("SDA_QUACK_PILOT_DB")
  if (nzchar(pilot)) {
    if (!identical(db_path, pilot) || basename(pilot) != "pilot.duckdb") {
      stop("Unexpected database in isolated Quack pilot.")
    }
    if (!exists("quack_client", mode = "function")) {
      source("r_scripts/lib/duckdb/quack_client.R", local = environment(duckdb_connect))
    }
    stopifnot(isTRUE(read_only) || isFALSE(read_only))
    token <- Sys.getenv(if (read_only) "QREADER" else "QWRITER")
    return(quack_client(
      Sys.getenv("QPORT"), token, Sys.getenv("QEXT"),
      server_sql = TRUE, read_only = read_only
    ))
  }

  db_dir <- dirname(db_path)
  if (!dir.exists(db_dir)) {
    stop("DuckDB directory does not exist: ", db_dir)
  }

  connect_once <- function() {
    key <- normalizePath(db_path, winslash = "/", mustWork = FALSE)
    drv <- duckdb::duckdb()
    assign(key, drv, envir = .duckdb_driver_cache)
    DBI::dbConnect(drv, dbdir = db_path, read_only = read_only)
  }

  con <- connect_once()
  is_healthy <- isTRUE(
    tryCatch({
      DBI::dbIsValid(con) && nrow(DBI::dbGetQuery(con, "SELECT 1 AS ok")) == 1
    }, error = function(e) FALSE)
  )
  if (is_healthy) {
    return(con)
  }

  # Retry once for transient invalid-handle cases observed in some environments.
  suppressWarnings(
    tryCatch(DBI::dbDisconnect(con, shutdown = TRUE), error = function(e) NULL)
  )
  con_retry <- connect_once()
  is_healthy_retry <- isTRUE(
    tryCatch({
      DBI::dbIsValid(con_retry) && nrow(DBI::dbGetQuery(con_retry, "SELECT 1 AS ok")) == 1
    }, error = function(e) FALSE)
  )
  if (!is_healthy_retry) {
    stop("DuckDB connection failed health check for: ", db_path)
  }

  con_retry
}

duckdb_lock_conflict <- function(error) {
  grepl("Could not set lock|Conflicting lock|database is locked",
        conditionMessage(error), ignore.case = TRUE)
}

duckdb_lock_owner <- function(error) {
  details <- conditionMessage(error)
  pid <- regmatches(details, regexpr("PID [0-9]+", details))
  if (length(pid)) paste("holder", pid) else "holder unknown"
}

# Batch classification jobs yield to the final refresh and short subtitle writes.
# Only admission is retried. Never replay a transaction or an API request.
duckdb_batch_connect <- function(db_path, read_only = FALSE) {
  marker <- Sys.getenv(
    "COLLECTION_ACTIVE_MARKER",
    file.path(dirname(dirname(db_path)), "Logs", "collection-active")
  )
  for (attempt in seq_len(61L)) {
    if (file.exists(marker)) {
      if (attempt == 61L) stop("Still waiting for collection marker: ", marker)
    } else {
      con <- tryCatch(
        duckdb_connect(db_path = db_path, read_only = read_only),
        error = base::identity
      )
      if (!inherits(con, "error")) return(con)
      if (!duckdb_lock_conflict(con) || attempt == 61L) stop(con)
    }
    if (attempt == 1L) message("Waiting for the shared DuckDB access window")
    Sys.sleep(5)
  }
}

# Retry only opening a reader. Never replay queries or publication callbacks.
dashboard_connect_reader <- function(database_path) {
  if (inherits(database_path, "dashboard_postgres")) return(dash_data_postgres_reader())
  for (delay in c(0.1, 0.2, 0.4, 0)) {
    con <- tryCatch(
      duckdb_connect(db_path = database_path, read_only = TRUE),
      error = base::identity
    )
    if (!inherits(con, "error")) return(con)
    if (!duckdb_lock_conflict(con)) stop(con)
    message("Dashboard DuckDB lock conflict pid=", Sys.getpid(), " ", duckdb_lock_owner(con))
    if (delay == 0) stop(con)
    Sys.sleep(delay)
  }
}

# These fixed query templates use question marks only for bound values.
lakehouse_bound_query <- function(con, query, params) {
  if (!length(params)) return(DBI::dbGetQuery(con, query))
  if (inherits(con, "PqConnection")) {
    marks <- gregexpr("?", query, fixed = TRUE)
    stopifnot(length(regmatches(query, marks)[[1]]) == length(params))
    regmatches(query, marks) <- list(paste0("$", seq_along(params)))
  }
  DBI::dbGetQuery(con, query, params = params)
}
