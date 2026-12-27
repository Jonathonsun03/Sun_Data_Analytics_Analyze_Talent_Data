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

# Only data from named, revision-tracked loaders belongs in the worker cache.
# Serialize on insertion so consumers cannot mutate another session's copy.
dashboard_worker_cache <- function(limit = 64 * 1024^2, capacity = 16L) {
  entries <- list()
  current <- NULL
  function(key, value) {
    if (is.null(key)) {
      entries <<- list()
      current <<- NULL
      return(invisible(NULL))
    }
    if (!identical(current, key$version)) {
      entries <<- list()
      current <<- key$version
    }
    if (missing(value)) {
      for (i in seq_along(entries)) {
        if (identical(entries[[i]]$key, key)) {
          hit <- entries[[i]]
          entries <<- c(list(hit), entries[-i])
          return(unserialize(hit$bytes))
        }
      }
      return(NULL)
    }
    if (utils::object.size(value) > limit) return(invisible(NULL))
    entry <- list(key = key, bytes = serialize(value, NULL))
    entry$size <- as.numeric(utils::object.size(entry))
    if (entry$size <= limit) {
      items <- c(list(entry), entries)
      sizes <- vapply(items, function(item) item$size, numeric(1))
      entries <<- items[seq_along(items) <= capacity & cumsum(sizes) <= limit]
    }
    invisible(NULL)
  }
}

dashboard_shared <- dashboard_worker_cache()

dashboard_stage <- function(stage, expr) {
  if (!identical(Sys.getenv("SDA_DASHBOARD_TIMINGS"), "1")) return(force(expr))
  start <- proc.time()[["elapsed"]]
  on.exit(message(sprintf("dashboard stage=%s elapsed_ms=%.1f",
                          stage, 1000 * (proc.time()[["elapsed"]] - start))))
  force(expr)
}

dashboard_reusable_revision <- function(version, codes) {
  is.data.frame(version) && all(c("source_name", "revision") %in% names(version)) &&
    !anyNA(version) && all(nzchar(version$revision)) &&
    sum(version$source_name == "publication") == 1L &&
    !any(paste0("paused:", codes) %in% version$source_name)
}

dashboard_session_cache <- function(
  database, revision = dashboard_revision, operation = NULL, shared = dashboard_shared
) {
  previous <- NULL
  if (!is.null(operation)) {
    stopifnot(operation %in% c("creator", "community", "video_catalog", "video_history"))
  }
  function(access, codes, filters, compute, prepared = NULL, snapshot = NULL) {
    if (!isTRUE(access$authorized) || !length(codes) ||
        !all(vapply(codes, dashboard_talent_is_authorized, logical(1), access))) {
      stop("Unauthorized dashboard selection.", call. = FALSE)
    }
    stage <- function(label, expr) dashboard_stage(paste(operation, label, sep = "."), expr)
    version <- stage("revision", {
      if (is.null(snapshot)) revision(database) else dashboard_connection_revision(snapshot)
    })
    reusable <- !is.null(operation) && inherits(database, "dashboard_postgres")
    if (is.null(version) || (reusable && !dashboard_reusable_revision(version, codes))) {
      if (reusable) shared(NULL)
      previous <<- NULL
      return(stage("live", force(compute)))
    }
    key <- list(operation = operation, database = database,
                socket = Sys.getenv("SDA_DASHBOARD_PG_SOCKET"),
                allowed = access$allowed_talent_codes, codes = codes,
                filters = filters, version = version)
    if (identical(previous$key, key)) return(stage("session_hit", previous$value))
    share <- reusable && Sys.getenv("SDA_DASHBOARD_SHARED_CACHE", "1") == "1"
    value <- if (share) stage("lookup", shared(key))
    if (!is.null(value)) {
      stage("shared_hit", NULL)
    } else {
      if (reusable && !is.null(prepared)) value <- stage("bundle", prepared(version))
      if (is.null(value)) {
        value <- stage("compute", force(compute))
        if (reusable && is.null(snapshot) &&
            !identical(version, stage("recheck", revision(database)))) return(value)
      } else {
        stage("bundle_hit", NULL)
      }
      if (share) stage("store", shared(key, value))
    }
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

# Release secondary outputs after the first response containing their data.
# Keep Shiny's normal hidden-tab suspension and avoid a browser dependency.
dashboard_after_flush <- function(session) {
  ready <- shiny::reactiveVal(FALSE)
  scheduled <- FALSE
  function() {
    if (!scheduled) {
      scheduled <<- TRUE
      session$onFlushed(function() ready(TRUE), once = TRUE)
    }
    shiny::req(ready())
  }
}
