# Called only by the disposable service test. Leave an uncommitted batch
# for the caller to disconnect and check through an independent session.
check_quack_replacement <- function(con, sentence_rows) {
  # A reader in a second session must see the previous complete publication.
  DBI::dbBegin(con)
  DBI::dbExecute(con, "DELETE FROM text.subtitle_sentence_units WHERE video_id = 'video-1'")
  assert_equal(DBI::dbGetQuery(con, "SELECT count(*) n FROM text.subtitle_sentence_units")$n,
               0, "Writer did not see its own delete")
  # Read from another process while the publisher sees an empty table.
  status <- system2(Sys.getenv("PILOT_PYTHON"), c("-B", "-m", "py_scripts.lib.quack_checks"), timeout = 30)
  stopifnot(status == 0L)
  observer <- dashboard_connect_reader(Sys.getenv("SDA_QUACK_PILOT_DB"))
  assert_equal(DBI::dbGetQuery(observer, "SELECT count(*) n FROM text.subtitle_sentence_units")$n,
               2, "Another session saw a partial publication")
  DBI::dbDisconnect(observer, shutdown = TRUE)
  DBI::dbRollback(con)

  # Exercise the transfer boundary independently of the two-sentence model stub.
  # Close a writer midway through replacement, without a commit or explicit rollback.
  many <- sentence_rows[rep(1L, 1551L), , drop = FALSE]
  many$sentence_number <- seq_len(nrow(many))
  many$sentence_unit_key <- paste0("synthetic-", many$sentence_number)
  many$sentence_text <- paste("It's a test — こんにちは", many$sentence_number)
  DBI::dbBegin(con)
  DBI::dbExecute(con, "DELETE FROM text.subtitle_sentence_units WHERE video_id = 'video-1'")
  quack_stage_frame(con, "subtitle_sentence_publish_rows", many)
  DBI::dbExecute(
    con,
    "INSERT INTO text.subtitle_sentence_units SELECT * FROM subtitle_sentence_publish_rows"
  )
  staged <- DBI::dbGetQuery(
    con,
    "SELECT sentence_text, source_subtitle_unit_keys FROM text.subtitle_sentence_units
     ORDER BY sentence_number"
  )
  assert_equal(staged$sentence_text, many$sentence_text, "Batch transfer changed text")
  assert_equal(staged$source_subtitle_unit_keys, many$source_subtitle_unit_keys, "Batch transfer changed keys")
}

# Instrument only this test's copy of the publisher, immediately after DELETE.
check_filtered_publication <- function(con, raw_units, blocks, sentences) {
  source("r_scripts/lib/dashboard/load.R")
  path <- Sys.getenv("SDA_QUACK_PILOT_DB")
  original <- sentences$text
  sentences$text <- c("Hello world!", "Welcome back!")
  read_text <- function(reader) {
    DBI::dbGetQuery(
      reader, "SELECT sentence_text FROM text.subtitle_sentence_units ORDER BY sentence_number"
    )$sentence_text
  }
  observed <- FALSE
  register <- subtitle_sentence_register_frame
  subtitle_sentence_register_frame <- function(con, name, frame) {
    if (name == "subtitle_sentence_publish_rows") {
      stopifnot(length(read_text(con)) == 0L)
      reader <- dashboard_connect_reader(path)
      on.exit(DBI::dbDisconnect(reader, shutdown = TRUE))
      stopifnot(identical(read_text(reader), original))
      end <- as.Date("2026-12-12")
      sizes <- vapply(c(7L, 30L), function(days) {
        start <- proc.time()[["elapsed"]]
        rows <- dashboard_snapshot_files(
          reader, "DEMO_JOHNNY", "lifecycle", end - days + 1L, end
        )$video_analytics
        message(sprintf("%d days, %d rows, %.3fs", days, nrow(rows), proc.time()[["elapsed"]] - start))
        nrow(rows)
      }, integer(1))
      stopifnot(sizes[1] > 0L, sizes[2] > sizes[1])
      status <- system2(Sys.getenv("PILOT_PYTHON"), c("-B", "-m", "py_scripts.lib.quack_checks", "ingest"), timeout = 45)
      stopifnot(status == 0L, identical(read_text(reader), original))
      observed <<- TRUE
    }
    register(con, name, frame)
  }
  publish <- publish_subtitle_reconstruction
  environment(publish) <- environment()
  elapsed <- system.time(publish(con, raw_units = raw_units, blocks = blocks,
    sentence_units = sentences, source_scope = "notebook_sample", dry_run = FALSE))
  reader <- dashboard_connect_reader(path)
  on.exit(DBI::dbDisconnect(reader, shutdown = TRUE))
  stopifnot(observed, identical(read_text(reader), sentences$text))
  message(sprintf("Instrumented publication including probes %.3fs", elapsed[["elapsed"]]))
  sentences
}
