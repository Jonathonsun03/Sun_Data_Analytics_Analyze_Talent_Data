# Schedule saved work ahead of fresh tracks, with the discovery order as the tie-breaker.
subtitle_backfill_prioritize_resumable_tracks <- function(
    tracks, db_path, source_scope, pipeline_version) {
  resumable <- tracks$has_database_checkpoint
  unchecked <- which(!resumable)
  tracks_by_video <- split(unchecked, tracks$video_id[unchecked])
  for (video_id in names(tracks_by_video)) {
    path <- subtitle_backfill_checkpoint_path(db_path, video_id)
    if (!file.exists(path)) next
    # Discovery can still proceed if a cache cannot be read. Validation at
    # processing time remains authoritative and reports any checkpoint errors.
    cache <- tryCatch(readRDS(path), error = function(error) NULL)
    indices <- tracks_by_video[[video_id]]
    resumable[indices] <- vapply(indices, function(index) {
      subtitle_backfill_cache_matches_track(
        cache, tracks[index, , drop = FALSE], source_scope, pipeline_version
      )
    }, logical(1))
  }
  tracks[c(which(resumable), which(!resumable)), , drop = FALSE]
}

subtitle_backfill_cache_matches_track <- function(cache, track, source_scope, pipeline_version) {
  required <- c(
    "video_id", "subtitle_language", "subtitle_track_type",
    "source_checksum_sha256", "source_scope", "pipeline_version",
    "status", "reconstruction_block_key", "punctuated_text", "punctuation_model"
  )
  if (!is.data.frame(cache) || !all(required %in% names(cache))) return(FALSE)
  language <- subtitle_sentence_single_value(track$subtitle_language, "subtitle language")
  track_type <- subtitle_sentence_single_value(track$subtitle_track_type, "subtitle track type")
  any(
    cache$video_id == track$video_id[[1]] &
      cache$subtitle_language %in% language &
      cache$subtitle_track_type %in% track_type &
      cache$source_checksum_sha256 == track$source_checksum_sha256[[1]] &
      cache$source_scope == source_scope &
      cache$pipeline_version == pipeline_version &
      cache$status == "complete" &
      !trimws(cache$reconstruction_block_key) %in% c(NA_character_, "") &
      !trimws(cache$punctuated_text) %in% c(NA_character_, "") &
      !trimws(cache$punctuation_model) %in% c(NA_character_, ""),
    na.rm = TRUE
  )
}
