# Use the same read-only snapshot for invalidation and the selected rows.
# No connection survives the request. Transcripts have no revision triggers.
dashboard_video_reader <- function(database, operation) {
  operation <- match.arg(operation, c("video_catalog", "video_history"))
  cache <- dashboard_session_cache(database, operation = operation)
  catalog <- identical(operation, "video_catalog")
  function(access, talent, video = NULL) {
    if (!isTRUE(access$authorized) || !dashboard_talent_is_authorized(talent, access)) {
      stop("Unauthorized dashboard selection.", call. = FALSE)
    }
    if (!catalog && (length(video) != 1L || is.na(video) || !nzchar(video))) {
      stop("A single video ID is required.", call. = FALSE)
    }
    if (!inherits(database, "dashboard_postgres")) {
      return(cache(access, talent, video, {
        if (catalog) dashboard_individual_video_catalog(database, talent)
        else dashboard_load_individual_video_history(database, talent, video)
      }))
    }
    con <- dashboard_stage(paste0(operation, ".connect"), dash_data_postgres_reader())
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ")
      cache(access, talent, video, {
        if (catalog) {
          published <- dashboard_summary_current(con, talent)
          dashboard_video_catalog_types(dashboard_video_rows(con, talent, published))
        } else {
          dashboard_video_history_rows(con, talent, video)
        }
      }, snapshot = con)
    })
  }
}
