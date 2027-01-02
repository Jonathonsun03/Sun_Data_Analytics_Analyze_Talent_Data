# CT104 adapter. No inference, model calls, dashboard writes or SSH.
library(DBI)
library(dplyr)
library(here)
library(purrr)
library(stringr)
library(tibble)
source(here("r_scripts", "lib", "utils", "datalake_root.r"))
source(here("r_scripts", "lib", "duckdb", "db_connect.R"))
for (name in c("clean_subtitles", "punctuation_client", "subtitle_units")) {
  source(here("r_scripts", "lib", "clean_data", "clean_subtitles", paste0(name, ".R")))
}
source(here("r_scripts", "lib", "duckdb", "subtitle_sentence_publish.R"))
for (name in c("tracks", "runtime", "checkpoints", "priority", "batch")) {
  source(here("r_scripts", "lib", "subtitle_backfill", paste0("subtitle_backfill_", name, ".R")))
}
source(here("r_scripts", "lib", "subtitle_backfill", "subtitle_exchange.R"))

main <- function(args) {
  config <- subtitle_backfill_config()
  stopifnot(length(talent_control_records()) > 0L)
  if (args[1] == "validate") {
    source(here("r_scripts", "lib", "subtitle_backfill", "subtitle_exchange_validate.R"))
    return(exchange_validate(args[2], config))
  }
  stopifnot(args[1] == "snapshot", length(args) %in% 2:3)
  con <- duckdb_connect(db_path = config$db_path, read_only = TRUE)
  on.exit(dbDisconnect(con, shutdown = TRUE))
  track <- exchange_track(con, config, if (length(args) == 3L) args[3] else NULL)
  if (!is.null(track)) exchange_snapshot(con, config, track, args[2])
}

main(commandArgs(trailingOnly = TRUE))
