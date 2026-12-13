# Child process of the isolated pilot. Never open the service-owned file.
if (!nzchar(Sys.getenv("SDA_QUACK_PILOT_DB"))) {
  message("Skipping isolated Quack test. Use py_scripts.run.check_quack_concurrency.")
  quit(save = "no", status = 0L)
}
source("r_scripts/lib/dashboard/load.R")
source("r_scripts/lib/duckdb/quack_client.R")
path <- commandArgs(trailingOnly = TRUE)[[1]]
stopifnot(basename(path) == "pilot.duckdb", file.exists(path))
if ("--offline" %in% commandArgs(trailingOnly = TRUE)) {
  result <- tryCatch(dashboard_connect_reader(path), error = base::identity)
  stopifnot(
    inherits(result, "error"),
    grepl("Could not attach the local Quack service", conditionMessage(result), fixed = TRUE)
  )
  message("Dashboard refused a direct open after service loss.")
  quit(save = "no", status = 0L)
}

exercise_client <- function() {
  con <- quack_client(Sys.getenv("QPORT"), Sys.getenv("QWRITER"), Sys.getenv("QEXT"))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  stopifnot(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM pilot_tx")$n == 0)
  duckdb::duckdb_register(con, "incoming", data.frame(i = 2L))
  DBI::dbBegin(con)
  DBI::dbExecute(con, "INSERT INTO pilot_tx SELECT * FROM incoming")
  stopifnot(DBI::dbGetQuery(con, "SELECT i FROM pilot_tx")$i == 2L)
  DBI::dbRollback(con)
  stopifnot(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM pilot_tx")$n == 0)
  DBI::dbExecute(con, "INSERT INTO pilot_tx VALUES (3)")
  rows <- DBI::dbGetQuery(con, dashboard_analytics_sql(), params = list("DEMO_JOHNNY"))
  stopifnot(nrow(rows) == 24982L)
}

if ("--writer" %in% commandArgs(trailingOnly = TRUE)) {
  exercise_client()
  quit(save = "no", status = 0L)
}
stopifnot(!nzchar(Sys.getenv("QWRITER")))

verify_reader <- function() {
  con <- dashboard_connect_reader(path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbCommit(con)
  error <- tryCatch(DBI::dbExecute(con, "INSERT INTO pilot_tx VALUES (4)"), error = base::identity)
  stopifnot(inherits(error, "error"), grepl("Authorization failed", conditionMessage(error), ignore.case = TRUE))
}
verify_reader()
catalog <- dashboard_unified_talent_catalog(path)
stopifnot(identical(catalog$talent_code, "DEMO_JOHNNY"))
end <- as.Date("2026-12-12")
overview <- dashboard_creator_overview(path, "DEMO_JOHNNY", end - 29L, end)
performance <- dashboard_creator_lifecycle(overview)
audience <- dashboard_creator_audience(overview)
stopifnot(
  nrow(overview$source_data$analytics) == 180L,
  nrow(performance$lifecycle$video_summary) > 0L,
  nrow(audience$audience_geography) == 240L
)
message("Creator Dashboard loaded during the owner's write transaction.")

compare_direct <- function() {
  direct <- DBI::dbConnect(
    duckdb::duckdb(shared_home = FALSE),
    dbdir = file.path(dirname(path), "baseline.duckdb"), read_only = TRUE
  )
  on.exit(DBI::dbDisconnect(direct, shutdown = TRUE))
  remote <- dashboard_connect_reader(path)
  on.exit(DBI::dbDisconnect(remote, shutdown = TRUE), add = TRUE)
  for (scope in c("latest", "audience", "lifecycle")) {
    read <- function(con) dashboard_snapshot_files(con, "DEMO_JOHNNY", scope, end - 29L, end)
    stopifnot(isTRUE(all.equal(read(direct), read(remote))))
  }
  sql <- paste(dashboard_analytics_sql(), "ORDER BY a.snapshot_date, a.video_id")
  query <- function(con) DBI::dbGetQuery(con, sql, params = list("DEMO_JOHNNY"))
  stopifnot(isTRUE(all.equal(query(direct), query(remote))))
}
compare_direct()
message("Direct and remote dashboard inputs matched, including the entire analytics history.")
