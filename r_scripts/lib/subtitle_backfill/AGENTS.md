# Subtitle backfill library rules

- Keep GPU experiments opt-in. Standard callers retain the serial model path.
- Use the canonical track reader, model identity and word-sequence validation, source checksums, checkpoint writer, speaker prompt, and transactional publisher.
- Keep excerpt checkpoints in a private per-run directory. Preview reconstruction must reject a missing isolated checkpoint directory and must never open the publisher.
- Prefetch at most one track ahead. The child may call the loopback FullStop endpoint and check the cooperative stop marker. It must not own a DuckDB connection, publish, or start or release the inference host.
- Reject missing or mismatched prefetch results. Do not silently fall back to the regular punctuation endpoint during the split pass.

## Scheduled handoff

- The child may persist only canonical, source-keyed punctuation checkpoints. Open and close DuckDB readers in the parent before forking. The parent alone owns speaker inference, run records, and publication.
- Write dashboard progress atomically to the matching run-token slot. Keep stage snapshots advisory so a display failure cannot change publication behavior.
