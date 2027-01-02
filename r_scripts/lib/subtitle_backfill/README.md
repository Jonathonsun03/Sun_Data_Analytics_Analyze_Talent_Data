# Subtitle backfill library

After PostgreSQL cutover, the final nightly DuckDB refresh supplies
`text.subtitle_units` and `catalog.videos` from the same committed snapshot.
Corrections replace prior source rows before discovery. The existing source
checksum controls checkpoint reuse and reprocessing. Sentence results,
checkpoints and attempts stay in DuckDB. The collection marker covers the
refresh. PostgreSQL file collection and API requests no longer reserve that
marker. Each connection retries lock conflicts for up to five minutes while
honoring stops and runtime limits. Attempt status writes allow up to five minutes for a refresh.
A cooperative stop or expired budget caps the remaining wait at 60 seconds.
Cancelled attempts and final run cleanup keep a 60-second grace per write.
Failed two-GPU attempts count toward the video limit. After a track failure,
an unhealthy inference API or dedicated FullStop tunnel ends the batch. A separate nightly publisher mirrors changed cleaned tracks to
PostgreSQL for client reads. Check the [nightly handoff](../../../bin/linux/analytics/README.md)
if the inventory is stale. The scheduled worker retains the GPU handoff.

Backfill functions are separated by responsibility:

| File | Responsibility |
| --- | --- |
| `subtitle_backfill_recovery.R` | Restarts scheduled batches after GPU outages within the same wrapper lock and stop token. |
| `subtitle_backfill_tracks.R` | Lists noncurrent tracks, loads sources, and rechecks checksums. |
| `subtitle_backfill_checkpoints.R` | Builds, loads, validates, and saves checkpoints. |
| `subtitle_backfill_priority.R` | Orders pending tracks by matching completed checkpoints. |
| `subtitle_backfill_database.R` | Records canonical run and attempt status. |
| `subtitle_backfill_access.R` | Short read/write connections, collection waits, and lock retries. |
| `subtitle_backfill_inference.R` | Runs or reuses punctuation for each block. |
| `subtitle_backfill_speakers.R` | Walks adjacent sentences and assigns inferred speaker turns. |
| `subtitle_speaker_client.R` | Qwen requests, prompt, and stop-aware retries. |
| `subtitle_speaker_checkpoints.R` | Atomic cache of successful speaker comparisons. |
| `subtitle_backfill_reconstruction.R` | Validates and publishes one reconstructed video. |
| `subtitle_backfill_runtime.R` | Loads runner settings and waits on collection. |
| `subtitle_backfill_controls.R` | Dashboard controls and monotonic runtime deadline. |
| `subtitle_backfill_batch.R` | Decides whether one candidate video needs reconstruction. |

The executable entrypoint is
`r_scripts/run/Subtitle_clean/backfill_subtitle_sentences.R`. The public Bash
wrapper is `bin/linux/subtitles/run_subtitle_sentence_backfill.sh`. Executable
batches with pending work perform the inference API readiness and conditional
wake-on-LAN check once before entering the per-video loop.

Each track actually entered by a batch is recorded in
`ops.subtitle_backfill_attempts` before processing starts and updated with its
terminal status, metrics, publication run ID, and error. This is the canonical
batch-membership source for operational reporting; the aggregate
`ops.pipeline_runs.error_summary` remains a concise run summary.

A cooperative dashboard stop request is checked between inference blocks,
speaker comparisons, retries, and videos. Completed checkpoint files are retained,
the batch is recorded as `cancelled`, and a later run resumes only incomplete work.
When an optional runtime budget expires, the batch records the time-limit reason
and finishes with the results published so far.
Existing lakehouses constrain attempt statuses, so the interrupted video is
recorded as `failed` with an explicit dashboard-stop reason, without a schema migration.
The shell wrapper owns run-token markers and exit cleanup in the narrow shared
`Logs/subtitle_sentence_backfill/control` directory; the dashboard checks its lock
before reporting that the run stopped.

The per-video flow is:

1. `subtitle_backfill_tracks.R` computes source checksums in the initial DuckDB
   query and excludes tracks already current for that checksum and pipeline.
   The runner puts tracks with matching, completed punctuation checkpoints
   from the filesystem or DuckDB first, before applying batch limits. The
   existing order breaks ties, and the runner validates blocks at reuse.
2. `subtitle_backfill_batch.R` loads each selected source track, rechecks its
   current status, and loads database checkpoints.
3. `subtitle_backfill_inference.R` reuses checkpoints or requests missing
   punctuation blocks, saving each successful response through
   `subtitle_backfill_checkpoints.R`.
4. `subtitle_backfill_database.R` opens a short write connection so the
   reconstruction can validate and publish through
   `r_scripts/lib/duckdb/subtitle_sentence_publish.R`.

After punctuation reconstruction, Qwen 3B evaluates adjacent sentences only
inside the same source-derived turn. Each request includes the two sentences
being compared and up to four preceding and four following sentences in
transcript order. Explicit `>>` boundaries are always preserved. The cumulative result is published as `inferred_speaker_turn_id`;
`speaker_turn_id` and `speaker_change` retain the source-caption interpretation.

The shared DuckDB table definitions remain in
`r_scripts/lib/duckdb/subtitle_sentence_schema.R` because they define canonical
storage rather than backfill execution.

## Scheduled Eastern cutoff and manual runtime budgets

The scheduled service starts after nightly success or an eligible fallback and stops admitting new
tracks at 2 p.m. Eastern. The admitted track can finish and publish after the cutoff.
When the cutoff leaves tracks queued, the batch summary records
`track_start_cutoff_reached=true`. A successful batch records `completed`.

Manual executable runs default to a 14,400-second (four-hour) processing budget from
runner configuration, including collection waits and inference startup. Override
with `SUBTITLE_BACKFILL_MAX_RUNTIME_SEC` or the wrapper's `--max-runtime-sec`;
zero disables that elapsed-time budget. The scheduled service uses its 2 p.m. Eastern
cutoff. Dry runs list candidates at any time of day.

The deadline shares the cooperative dashboard stop condition. It is checked
between videos, punctuation blocks, speaker comparisons and retries, and while
waiting for database access. An in-flight model request may finish up to its
configured timeout; completed work is saved before the next stop check. A
transaction already executing is allowed to finish. Terminal bookkeeping has a
bounded collection wait and lock retries, then the inference reservation is
released. Consequently this is four hours plus drain/cleanup time, not SIGKILL
at exactly four hours.

Punctuation retains its existing checkpoint format. Each video's adjacent
`.rds.speakers.rds` file stores successful classifications and an identity hash
covering the source checksum, track, pipeline, reconstructed sentences, model,
endpoint, prompt, and context window. Each result is saved atomically before proceeding. Changed
identity or `--force` prevents reuse; failed requests are never cached. Turn IDs
are rebuilt from cached labels and explicit boundaries on resume. Direct callers
must supply `speaker_cache_identity` to opt into persistent speaker reuse.

All runner reads and writes, including run/attempt bookkeeping, now observe the
collection marker and retry lock conflicts. This is cooperative priority, not a
cross-process transaction lock: another process can start after the marker
check, so retries remain necessary. No global coordinator or database migration
is introduced. The runner still closes DuckDB before inference. Terminal status
writes can fail if collection or another database user outlasts the cleanup grace;
saved inference checkpoints survive those failures.

Focused checks: `test_subtitle_resume_budget.R`, `test_subtitle_speaker_turns.R`,
`test_subtitle_backfill_runner_controls.R`, and `test_subtitle_sentence_backfill.R`
under `r_scripts/tests/`.

The existing reconstruction function retains its longer signature and sequential
validation/publication flow to preserve callers; cache, transport, access, and
stop logic are extracted into the focused modules above rather than expanded
inline. The existing checkpoint module retains its database row-schema helpers
and file interface; new speaker persistence is in its own module.

## Read-only failure audit

Run `r_scripts/run/Subtitle_clean/audit_subtitle_backfill.R` from the repository
root using the scheduled service's R executable, library paths, and environment.
It prints the Git revision, helper fingerprints, R/package versions, stage
timings, and active call names on failure. It reuses existing punctuation
checkpoints and suppresses checkpoint writes and publication. Missing or invalid
cached punctuation fails the audit rather than requesting new punctuation.

```bash
Rscript --vanilla r_scripts/run/Subtitle_clean/audit_subtitle_backfill.R LcqXuzMFT8g mock
Rscript --vanilla r_scripts/run/Subtitle_clean/audit_subtitle_backfill.R LcqXuzMFT8g live 1
```

Mock mode exercises the speaker-turn loop with `uncertain` responses for uncached
comparisons. Live mode sends at most the specified number of uncached speaker
comparisons (default one), with one attempt and a maximum 30-second timeout per
request; remaining comparisons use mock responses. Live mode requires an already
available API. Audit results are diagnostic only, not publishable coding or
speaker-turn results. Redirect logs to a DataLake output location when retaining
or comparing runs across machines.

## Per-talent processing pause

The shared lifecycle policy filters paused talent codes at discovery and rechecks
between videos, punctuation blocks, speaker comparisons/retries, and before
publication. A pause preserves checkpoints and drains the current batch safely.
The next run skips paused talents. Archive alone does not pause this workflow.
Read `py_scripts/lib/talent_lifecycle/README.md` for the shared mount setup.

## Manual two-GPU pilot

See the [runner README](../../run/Subtitle_clean/README.md) for selection, isolation, validation, and publication rules. `subtitle_gpu_pilot.R` owns the bounded comparison and one-track prefetch. The canonical publisher owns every full-track write.

## Scheduled GPU handoff

See the [runner README](../../run/Subtitle_clean/README.md#scheduled-two-gpu-handoff) for the service setup and rationale. `subtitle_backfill_gpu_split.R` owns the one-track punctuation worker and SSH tunnel. `subtitle_backfill_progress.R` writes token-scoped stage snapshots for the dashboard.

## Diagnosing database contention

After the next normal start, inspect the existing service journal with
`journalctl --user -u sun-data-subtitle-backfill.service -o short-iso-precise --since today`.
Compare timestamps and process IDs with the dashboard server's lock messages.
Each successful open records read or write mode. The close message measures
from the start of the successful connection attempt through disconnect,
including setup and cleanup. This is an upper bound on that connection's
lock time. A collection marker wait occurs before the connection attempt.

If a request fails, capture the error and run
`lslocks --notruncate --output PID,COMMAND,MODE,PATH | grep talent_lakehouse.duckdb`
on the analytics host while it is blocked. Compare the holder with the
backfill PID and mode. A reader can block another writer. A running GPU
stage or a held job lock alone does not establish a database lock.

Only failed connection attempts retry. Once a callback starts, its failures
propagate after disconnect so a partially completed operation is never
automatically replayed by the connection helper.

## CT104 subtitle exchange and publication

The remote worker uses the restricted subtitle-v1 endpoint in
`py_scripts/run/subtitle_exchange.py`. The CT104 claim manager selects one
eligible English full track, checks processing controls and exports an isolated
snapshot. The R adapter validates the source checksum and seeds matching
checkpoints. On return the endpoint verifies the packet, snapshot and source
before transactional publication. The CT104 path unit
`sda-subtitle-publication.path` triggers `sda-publish-dashboard.service`
for PostgreSQL publication. The acceptance service and timer under
`config/systemd` are host-specific CT100 templates.

During nightly ingestion, new claims and result imports can be deferred.
Inspect the owner and its heartbeat under `Processed/Talent_Data/subtitle-v1`
and compare the claimed video with the stage files under
`Talent_data/Logs/subtitle_sentence_backfill/control`. Keep tokens private.
Check the worker before interpreting a quiet heartbeat. Historical running
attempts in DuckDB do not establish live ownership. Never clear an owner,
checkpoint or lock to speed up publication.

Use the same selection as `exchange_track()` for backlog. Start with
`list_subtitle_backfill_tracks(..., exclude_current = TRUE)`, full_track
and subtitle_sentence_v2. Apply processing policy, require known English
and a nonempty track type, and report the active claim separately. Raw video
count minus sentence video count includes ineligible tracks. Check recent
attempts and block status in `ops.subtitle_backfill_attempts` and
`ops.subtitle_reconstruction_blocks`. Confirm the dashboard writer committed
and compare published video IDs in `text.subtitle_sentence_units` with the
eligible DuckDB results.

Run `python -m unittest py_scripts.tests.test_subtitle_exchange` from the
analysis repository root. The isolated round trip requires
`SDA_TEST_SUBTITLE_FIXTURE`. Never point a test at production.
