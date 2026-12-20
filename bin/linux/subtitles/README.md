# Subtitles Runner

## Canonical DuckDB sentence backfill

The maintained full-track sentence backfill reads canonical raw rows from
`text.subtitle_units`, closes DuckDB, and runs all inference for that video.
Each successful block is saved immediately to one persistent RDS checkpoint file
per video. After inference, the runner opens DuckDB, rechecks the source checksum,
and transactionally publishes completed checkpoints and sentence rows to
`text.subtitle_sentence_units` with `source_scope = 'full_track'`.

Inventory the work without model calls or database writes:

```bash
bin/linux/subtitles/run_subtitle_sentence_backfill.sh --dry-run
```

Run a one-video pilot:

```bash
bin/linux/subtitles/run_subtitle_sentence_backfill.sh \
  --execute \
  --video-id VIDEO_ID
```

Process a bounded number of videos that actually need work:

```bash
bin/linux/subtitles/run_subtitle_sentence_backfill.sh \
  --execute \
  --max-new-videos 10
```

Manual executable runs default to a four-hour processing budget (14,400 seconds),
then stop cooperatively and resume saved punctuation and speaker comparisons next run.
Use `--max-runtime-sec N` to override it; `0` disables it. The budget starts with
the runner, so missed-run catch-up uses four hours from that later start. Allow
additional time for the current request, transaction, and cleanup; no hard kill
is used. An already-running R process keeps its previously loaded code/settings.

The initial DuckDB query excludes tracks already current for the exact source
checksum and pipeline version. Tracks with matching completed checkpoints
are queued first. `--max-videos` limits that filtered candidate
list; with `--force`, it limits the unfiltered list. `--max-new-videos` remains
the batch work limit, and the options can be combined.

Before an executable batch processes its first video, it checks the inference
API. A ready API skips wake-on-LAN. If the API is unavailable, the runner sends
one wake packet and waits for the host, container, and API, stopping after the
configured readiness timeout rather than polling indefinitely.

On CT 104, run `bash bin/linux/subtitles/install_nightly_handoff.sh` as
jonathon from the repository root. Use `--check` for read-only preflight.
The installer disables the legacy 07:00 user timer only after verifying
the system handoff. The user manager requires lingering and UID 1000.

The midnight Eastern nightly service runs collection, DuckDB refresh and
PostgreSQL dashboard publication. Its OnSuccess starts
`sda-subtitle-handoff.service`. Before 14:00 America/New_York this waits
for the user oneshot to finish, then starts the protected PostgreSQL
dashboard publisher again. A successful manual nightly retry also triggers
the handoff.

OnFailure starts `sda-subtitle-fallback.service` only for a nightly command
that exits with an error before 14:00 Eastern. It requires the data mount
and starts the same user worker. The worker refuses to start with a collection
marker present, reads committed DuckDB tracks and filters paused and current
work before waking the GPU. If no eligible backlog exists the GPU stays idle.
A failed nightly run stays failed. The fallback leaves cleaned results in
DuckDB for the next normal dashboard publication because that publisher also
writes unrelated labels. It never starts collection or refreshes DuckDB.

After installation, check `systemctl show talent_analytics_nightly.service
-p OnSuccess -p OnFailure` for both units. To disable fallback alone, remove
the OnFailure line from the installed `zzzz-subtitles.conf` and run
`sudo systemctl daemon-reload`. The normal handoff remains in place.

After a finalized batch with both published and failed tracks, the runner
returns 10. The scheduled user unit accepts 10 so the system handoff can
run the protected dashboard publisher. Manual runs still return 10.
The batch remains failed in `ops.pipeline_runs`, individual failures remain
in `ops.subtitle_backfill_attempts`, and the dashboard control reports partial
completion. Check the publisher journal separately for a committed transaction.
All-failed batches and fatal errors still block publication. Stop handling
is unchanged. A direct user-service start alone does not run the publisher.

Upgrade the worker template with the installer above. Verify
`systemctl --user show sun-data-subtitle-backfill.service -p SuccessExitStatus`
includes 10. Until the template is installed, mixed results still defer
publication. Test locally with
`Rscript --vanilla r_scripts/tests/test_subtitle_backfill_runner_controls.R`.
The synthetic batch checks two commits, a failed middle video and a retry
that selects only the failed video.

The runner wakes the inference host for eligible work, manages CT 106 and
stops admitting videos at 14:00 Eastern. The current video can finish.
See the [runner README](../../../r_scripts/run/Subtitle_clean/README.md#scheduled-two-gpu-handoff).

```bash
systemctl list-timers talent_analytics_nightly.timer
journalctl -u sda-subtitle-handoff -u sda-subtitle-fallback -u sda-publish-dashboard
journalctl --user -u sun-data-subtitle-backfill.service
```

To roll back while idle, remove only the installed nightly drop-in
`zzzz-subtitles.conf`, reload the system manager, restore the user service
from its `.before-handoff` copy, reload the user manager and re-enable the
legacy user timer. Its persistent schedule can trigger catch-up on start.

The runner waits before DuckDB reads, publication, and bookkeeping writes while
`<TALENT_DATALAKE_ROOT>/Logs/collection-active` exists. Set
`COLLECTION_ACTIVE_MARKER` in both repositories only when the collection and
analytics environments need an explicit shared path. Database access checks the marker every second; other collection waits
check at most every three seconds. Inference already in progress finishes without checking the
marker; its DuckDB publication waits until collection removes the marker.

The Bash file is only the command-line wrapper. Its R entrypoint is
`r_scripts/run/Subtitle_clean/backfill_subtitle_sentences.R`; focused reusable
functions live in `r_scripts/lib/subtitle_backfill/`. Their individual
responsibilities and execution order are mapped in that directory's `README.md`.

For a missed morning run, after successful ingestion, use the system handoff during the normal window.
It survives terminal disconnects and respects the 2 p.m. Eastern cutoff. If the last
run was interrupted, startup validates ownership and wakes the inference host
before releasing the old reservation. Leave the saved lock files in place.

```bash
sudo systemctl start --no-block sda-subtitle-handoff.service
```

For an individual video outside the schedule, run the same wrapper under
systemd from the repository root. Replace VIDEO_ID with the exact ID.

```bash
systemd-run --user --collect --working-directory="$PWD" \
  --setenv=INFERENCE_MANAGE_CONTAINER=true --setenv=SUBTITLE_BACKFILL_TWO_GPU=true \
  "$PWD/bin/linux/subtitles/run_subtitle_sentence_backfill.sh" --execute --video-id VIDEO_ID --max-videos 1
```

Start the complete backfill in a detached tmux session:

```bash
bin/linux/subtitles/start_subtitle_sentence_backfill_tmux.sh
```

The launcher prints the tmux session name and persistent DataLake log path.
Use:

```bash
tmux attach -t subtitle-sentence-backfill
```

Detach without stopping the process with `Ctrl+B`, then `D`. Completed tracks
are checksum- and pipeline-version-aware and are skipped on another run.
Completed blocks for an interrupted track are also reused, so restarting the
same command resumes rather than repeating successful FullStop requests or
speaker comparisons saved by the updated runner. The
administration dashboard stop control writes
`<TALENT_DATALAKE_ROOT>/Logs/subtitle_sentence_backfill/control/stop.request`. The runner
checks it between model operations, records a clean `cancelled` result, and removes
the request. A request already in flight can continue until its configured timeout.

The shell wrapper holds `control/run.lock`, publishes a unique `control/active`
run token, and records `control/last.result` after R exits. Requests target that
token. The dashboard confirms exit by checking the lock, so stale markers do not
claim that a process is running. CT 110 mounts only this control directory writable
at `/run/sun-data-transcript-control`; its main DataLake mount remains read-only.
Its dashboard service overrides `SUBTITLE_BACKFILL_ACTIVE_MARKER` and
`SUBTITLE_BACKFILL_STOP_REQUEST` to paths under that directory.

Failed blocks receive up to three attempts per run by default. Only successful
responses are saved locally; restarting retries unfinished blocks. `--retry-failed`
still resets exhausted legacy failed checkpoints already stored in DuckDB.
Use `--force` only when intentionally rebuilding already-current tracks.

The checkpoint directory defaults to
`<Talent DataLake root>/Processed/subtitle_backfill_checkpoints/`, derived from the
configured lakehouse path. Override it with `SUBTITLE_BACKFILL_CHECKPOINT_DIR` if
needed; use a persistent directory outside the staging tree cleared by refresh.
Each video has one hash-named `.rds` file containing its existing checkpoint rows
and deterministic source/block keys. Writes replace that file atomically. Files
remain after publication for recovery; DuckDB remains the authoritative store.

No DuckDB reads or writes occur inside the per-video inference loop. The final
save allows up to 61 connection attempts for lock conflicts with a five-second
sleep, using the existing helper. Other errors fail immediately. If retries are
exhausted, keep the checkpoint file and rerun the same command: successful model
calls are reused. Source changes prevent stale publication. The existing run-log
updates still use short connections at the start and end of the overall run.

DuckDB permits only one process that can write at a time. Close Quarto previews,
interactive R sessions, or dashboards that hold the talent lakehouse open
before starting the backfill.

## `run_subtitle_clean.sh`

Wrapper script for:

- `r_scripts/run/Subtitle_clean/run_subtitle_pipeline.R`

This runs subtitle cleaning for selected talents and writes outputs to each talent's `Subtitles/Processed` + `Subtitles/RData`, plus summary files in:

- `<Talent>/Subtitles/Sentence_Units/<video>_subtitles.parquet`
- `<Processed>/Talent_Data/subtitle_analysis/subtitle_summary.csv`
- `<Processed>/Talent_Data/subtitle_analysis/subtitle_quotes_sample.csv`
- `<Processed>/Talent_Data/subtitle_analysis/subtitle_ena_units.csv`
- `<Processed>/Talent_Data/subtitle_analysis/subtitle_ena_units.txt` (optional)

### Basic usage

Run for all talents:

```bash
bin/linux/subtitles/run_subtitle_clean.sh
```

Run for one talent query:

```bash
bin/linux/subtitles/run_subtitle_clean.sh --talent-query "Avaritia"
```

### Options

- `--talent-query VALUE`
  - Selector passed to `select_talent()` (default: `all`)
- `--datalake-root PATH`
  - Overrides `TALENT_DATALAKE_ROOT`
- `TALENT_PROCESSED_ROOT` (env var)
  - Optional override for processed output root. If not set, defaults to:
  - `dirname(TALENT_DATALAKE_ROOT)/Processed/Talent_Data`
- `--quotes-per-talent N`
  - Sets `SUBTITLE_QUOTES_PER_TALENT` (default: `3`)
- `--context-rows N`
  - Sets `SUBTITLE_CONTEXT_ROWS` (default: `10`)
- `--top-k-sheets N`
  - Sets `SUBTITLE_TOP_K_SHEETS` (default: `1`)
- `--pause-gap-sec N`
  - Sets `SUBTITLE_PAUSE_GAP_SEC` used to insert pause units (default: `2.0`)
- `--n-cores N`
  - Sets `SUBTITLE_N_CORES` for parallel processing across talents / ENA builds (default: `1`)
- `--write-ena-txt`
  - Sets `SUBTITLE_WRITE_ENA_TXT=true` and writes a human-readable ENA text file
- `--reclean`
  - Sets `SUBTITLE_RECLEAN=true` and reprocesses existing subtitle files (`skip_existing = FALSE`)
- `--ena-as-final`
  - Sets `SUBTITLE_ENA_AS_FINAL=true` and writes ENA rows back to each video's
  - `<Talent>/Subtitles/Processed/<video>_subtitles.csv` as the final per-video format
- `SUBTITLE_PUNCTUATION_ENABLED` (env var)
  - Enables the sentence reconstruction stage (default: `true`)
- `SUBTITLE_PUNCTUATION_URL` (env var)
  - Punctuation endpoint (default: `http://192.168.1.173:8000/v1/punctuate`)
- `SUBTITLE_PUNCTUATION_TIMEOUT_SEC` (env var)
  - Per-block HTTP timeout in seconds (default: `120`)
- `SUBTITLE_BLOCK_TARGET_WORDS` / `SUBTITLE_BLOCK_MAX_WORDS` (env vars)
  - Approximate punctuation block size (defaults: `175` / `200`)
- `SUBTITLE_PUNCTUATION_ALLOW_UNKNOWN_LANGUAGE` (env var)
  - Treat legacy cleaned files without language metadata as English (default: `true`)
- `-h`, `--help`
  - Show help

### Example with explicit datalake root

```bash
bin/linux/subtitles/run_subtitle_clean.sh \
  --datalake-root /mnt/datalake/Datalake/Sun_Data_Analytics/Talent_data \
  --talent-query all \
  --pause-gap-sec 2.0 \
  --n-cores 4 \
  --write-ena-txt
```

Force full reclean (overwrite processed subtitle CSVs):

```bash
bin/linux/subtitles/run_subtitle_clean.sh --reclean
```

Force ENA as final per-video output format:

```bash
bin/linux/subtitles/run_subtitle_clean.sh --reclean --ena-as-final
```

### Weekly run (cron example)

Run every Sunday at 02:15:

```cron
15 2 * * 0 cd /home/jonathon/sun_data_analytics_projects/Sun_Data_Analytics_Analyze_Talent_Data && bin/linux/subtitles/run_subtitle_clean.sh >> /tmp/subtitle_clean.log 2>&1
```

### Notes

- The pipeline uses `skip_existing = TRUE`, so existing processed subtitle files are skipped and only new files are cleaned.
- If a processed file is deleted, that source file will be reprocessed on the next run.
- Use `--reclean` when you want to overwrite/rebuild all existing processed subtitle outputs.
- Sentence reconstruction reads the cleaned caption rows and writes separate Parquet files; it does not replace the cleaned CSVs.
- FullStop is only called for English tracks. Legacy cleaned CSVs do not contain language metadata, so unknown language is treated as English unless `SUBTITLE_PUNCTUATION_ALLOW_UNKNOWN_LANGUAGE=false`.

### Run sentence reconstruction for one cleaned file

The sentence stage can run independently without downloading or cleaning subtitles again:

```bash
Rscript --vanilla r_scripts/run/Subtitle_clean/run_sentence_reconstruction.R \
  "/path/to/Subtitles/Processed/video_subtitles.csv" \
  "/path/to/Subtitles/Sentence_Units/video_subtitles.parquet" \
  en \
  "Talent Name"
```
