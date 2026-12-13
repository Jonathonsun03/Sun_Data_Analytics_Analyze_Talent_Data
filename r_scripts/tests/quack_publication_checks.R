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
