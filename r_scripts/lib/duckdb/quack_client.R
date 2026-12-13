# Opt-in Quack 2.0.1 client for the disposable service pilot only.
# CONNECT routes SQL to the server. Bound parameters must be quoted before
# preparing the remote statement. Keep the ordinary DBI methods unchanged.
quack_dbi_method <- function(operation) {
  force(operation)
  function(conn, statement, ..., params = NULL) {
    local <- methods::as(conn, "duckdb_connection")
    if (!is.null(params)) {
      if (!is.list(params) || any(lengths(params) != 1L)) {
        stop("Quack pilot accepts only scalar parameters.")
      }
      statement <- as.character(DBI::sqlInterpolate(local, statement, .dots = params))
    }
    operation(local, statement, ...)
  }
}

quack_client <- function(port, token, extension, server_sql = FALSE, read_only = FALSE) {
  if (!requireNamespace("duckdb") || packageVersion("duckdb") != "2.0.1") {
    stop("Use the isolated DuckDB 2.0.1 library.")
  }
  stopifnot(grepl("^[0-9]{1,5}$", port), grepl("^[0-9a-f]{48}$", token))
  if (!methods::isClass("SdaQuackConnection")) {
    methods::setClass("SdaQuackConnection", contains = "duckdb_connection")
    for (generic in c("dbGetQuery", "dbExecute")) {
      methods::setMethod(
        getExportedValue("DBI", generic), c("SdaQuackConnection", "character"),
        quack_dbi_method(getExportedValue("DBI", generic)),
        where = environment(quack_client)
      )
    }
  }

  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), dbdir = ":memory:")
  ready <- FALSE
  on.exit(if (!ready) DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, paste("LOAD", DBI::dbQuoteString(con, normalizePath(extension, mustWork = TRUE))))
  attach_sql <- sprintf(
    "ATTACH 'quack:127.0.0.1:%s' AS remote (TOKEN '%s')", port, token
  )
  tryCatch(
    DBI::dbExecute(con, attach_sql),
    error = function(e) stop("Could not attach the local Quack service.", call. = FALSE)
  )
  DBI::dbExecute(con, if (server_sql || read_only) "CONNECT remote" else "USE remote")
  if (read_only) DBI::dbExecute(con, "BEGIN TRANSACTION READ ONLY")
  client <- methods::new("SdaQuackConnection", con)
  ready <- TRUE
  client
}

# Registered R data frames are process-local. Transfer the publisher's scalar
# columns and lineage lists to a typed temporary table in the same transaction.
quack_stage_frame <- function(con, name, frame) {
  target <- switch(name,
    subtitle_sentence_publish_rows = "text.subtitle_sentence_units",
    subtitle_block_publish_rows = "ops.subtitle_reconstruction_blocks",
    stop("Unsupported pilot staging table.")
  )
  table <- DBI::dbQuoteIdentifier(con, name)
  DBI::dbExecute(con, paste("CREATE TEMP TABLE", table, "AS FROM", target, "LIMIT 0"))
  fields <- DBI::dbGetQuery(con, paste("FROM", table, "LIMIT 0"))
  stopifnot(setequal(names(frame), names(fields)), !anyDuplicated(names(frame)))
  frame <- frame[names(fields)]
  quote_column <- function(column) {
    if (!is.list(column)) return(as.character(DBI::dbQuoteLiteral(con, column)))
    vapply(column, function(keys) {
      stopifnot(is.character(keys))
      paste0("[", paste(DBI::dbQuoteString(con, keys), collapse = ","), "]")
    }, character(1))
  }
  for (first in seq.int(1L, nrow(frame), by = 100L)) {
    rows <- first:min(first + 99L, nrow(frame))
    columns <- lapply(frame[rows, , drop = FALSE], quote_column)
    values <- do.call(paste, c(unname(columns), sep = ","))
    DBI::dbExecute(con, paste0("INSERT INTO ", table, " VALUES (", paste(values, collapse = "),("), ")"))
  }
  invisible(TRUE)
}

quack_drop_frame <- function(con, name) {
  table <- DBI::dbQuoteIdentifier(con, name)
  DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS temp.main.", table))
}
