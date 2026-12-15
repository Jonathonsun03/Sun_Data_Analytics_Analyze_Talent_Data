suppressPackageStartupMessages({
  library(dplyr)
  library(here)
  library(readr)
})

source(here::here("r_scripts", "lib", "utils", "repo_env.R"))
source(here::here("r_scripts", "lib", "utils", "datalake_root.r"))
source(here::here("r_scripts", "lib", "duckdb", "db_connect.R"))
source(here::here("r_scripts", "lib", "duckdb", "viewer_activity_schema.R"))
source(here::here("r_scripts", "lib", "duckdb", "viewer_activity_publish.R"))

env_flag <- function(name, default = FALSE) {
  value <- tolower(trimws(Sys.getenv(
    name,
    unset = if (isTRUE(default)) "true" else "false"
  )))
  value %in% c("1", "true", "yes", "on")
}

load_repo_env(repo_root = here::here())
mapping_path <- here::here("config", "dashboard", "company_talents.csv")
if (!file.exists(mapping_path)) {
  stop("Company talent mapping not found: ", mapping_path, call. = FALSE)
}

company_memberships <- readr::read_csv(
  mapping_path,
  show_col_types = FALSE,
  progress = FALSE,
  col_types = readr::cols(.default = readr::col_character())
)
mapping_checksum <- digest::digest(
  file = mapping_path,
  algo = "sha256",
  serialize = FALSE
)
dry_run <- env_flag("VIEWER_ACTIVITY_PUBLISH_DRY_RUN", default = TRUE)
run_viewer_activity <- function(mode) {
  if (mode != "duckdb") {
    if (!mode %in% c("preview", "rollback", "apply")) stop("Invalid viewer publication mode")
    if (mode == "apply" && !identical(Sys.getenv("VIEWER_ACTIVITY_PUBLISH_DRY_RUN"), "false")) {
      stop("Set VIEWER_ACTIVITY_PUBLISH_DRY_RUN=false explicitly to commit")
    }
    source(here::here("r_scripts", "lib", "dashboard", "data", "postgres.R"))
    source(here::here("r_scripts", "lib", "duckdb", "viewer_activity_postgres.R"))
    source(here::here("r_scripts", "lib", "duckdb", "viewer_activity_output.R"))
    pg <- if (mode == "preview") dash_data_postgres_reader() else viewer_pg_writer()
    on.exit(DBI::dbDisconnect(pg), add = TRUE)
    return(viewer_pg_refresh(pg, company_memberships, mapping_checksum, mode))
  }
  db_path <- talent_lakehouse_db_path()

  message("DuckDB: ", db_path)
  message("Company mapping: ", mapping_path)
  message("Dry run: ", dry_run)

  con <- duckdb_connect(db_path = db_path, read_only = dry_run)
  on.exit(
    suppressWarnings(
      tryCatch(
        DBI::dbDisconnect(con, shutdown = TRUE),
        error = function(e) NULL
      )
    ),
    add = TRUE
  )

  publish_viewer_activity(
    con = con,
    company_memberships = company_memberships,
    company_mapping_checksum = mapping_checksum,
    dry_run = dry_run
  )
}

args <- commandArgs(trailingOnly = TRUE)
mode <- if (!length(args)) "duckdb" else switch(
  paste(args, collapse = " "),
  "--postgres-preview" = "preview",
  "--postgres-rollback" = "rollback",
  "--postgres-apply" = "apply",
  stop("Unknown viewer activity arguments")
)
result <- run_viewer_activity(mode)
print(result$source_summary)
if (!is.null(result$row_counts)) {
  print(result$row_counts)
}
if (isTRUE(result$published)) {
  message("Published viewer activity run: ", result$pipeline_run_id)
} else {
  message("No persistent changes. Completed mode: ", mode)
}
