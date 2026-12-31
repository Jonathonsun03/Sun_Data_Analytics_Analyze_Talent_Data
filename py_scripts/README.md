# py_scripts

This directory contains the maintained Python code for the repository.

## Environment setup

Create a project-local virtual environment and install the Python dependencies:

```bash
python3 -m venv .venv
.venv/bin/python -m pip install --upgrade pip
.venv/bin/python -m pip install -r py_scripts/requirements.txt
```

Select `.venv/bin/python` as the Python interpreter and notebook kernel in VS Code.
Most runnable Python scripts use only the standard library. The packages in
`requirements.txt` also support notebooks, DuckDB, and private Google Sheet reads.

The title-tag normalization review under
`py_scripts/notebooks/model_tests/tag_normalization/` uses deterministic rules
for transparent surface equivalences and RapidFuzz for conservative lexical
alias consolidation with numeric and compound-tag guardrails. Semantic
embeddings and topic clustering are deferred until tags have compatible
descriptor types.

Production uses the same functions through `lib/tag_normalization.py` and
`run/publish_tag_normalization.py`. The publisher previews by default and uses
`--execute` to activate a versioned mapping in the unified DuckDB.

## Structure

- `run/`
  - runnable Python entrypoints
  - these are task and pipeline scripts that can be executed directly
- `lib/`
  - reusable Python helpers shared by the runnable entrypoints
- `notebooks/`
  - inspectable Python analyses and model tests
  - the tag-normalization review lives under
    `notebooks/model_tests/tag_normalization/`
  - the [CP13 coding reproduction study](notebooks/model_training/README.md)
    uses the runner under `run/model_training/`

## Current stream-summary runners

- `run/stream_summaries/summary_classification/summary_classification_incremental.py`
- `run/stream_summaries/monetary_analysis/monetary_summary_classification_incremental.py`
- `run/stream_summaries/streamer_personality/personality_profile_v3_incremental_open_coding.py`
- `run/stream_summaries/streamer_personality/personality_profile_synthesis.py`
- `run/stream_summaries/streamer_personality/build_shared_behavior_baseline.py`
- `run/stream_summaries/streamer_personality/build_unique_personality_profiles.py`

## Other maintained entrypoints

- `run/demo_data/generate_demo_talent_dataset.py`
  - creates a synthetic talent folder in the datalake
  - writes realistic-looking analytics, monetary, demographic, geography, and isolated title-classification CSVs
  - intended for client-safe sample Bundle A/B reports without using real talent data
- `run/sync_cloudflare_permissions.py`
  - legacy importer for a private Google Sheet permission snapshot
  - not part of the current D1-first onboarding workflow
- `run/sync_d1_talent_catalog.py`
  - reads `catalog.talents` from DuckDB in read-only mode
  - maps exact talent codes and display metadata into Cloudflare D1
  - defaults to a production-safe preview and never changes client assignments

## D1 talent catalog synchronization

Cloudflare D1 is the single source of truth for client identities and
permissions. DuckDB remains the analytical source of truth for the talent
catalog because its exact `talent_code` values are the keys used by dashboard
queries. The synchronization copies only catalog metadata into D1; it never
grants a product or talent to a client.

Preview DuckDB-to-D1 changes:

```bash
.venv/bin/python py_scripts/run/sync_d1_talent_catalog.py
```

Apply pending D1 migrations and the idempotent upsert after reviewing the
preview:

```bash
.venv/bin/python py_scripts/run/sync_d1_talent_catalog.py --apply
```

The script reads the repository's configured DuckDB path, uses the sibling
applications repository's local Wrangler installation and Cloudflare token, and
takes an exclusive lock to prevent overlapping runs. Existing D1 talent IDs are
preserved when an exact display-name match is attached to a DuckDB code, so
existing client assignments are not broken.

An hourly user-systemd template is checked in under `config/systemd/`. Install
it with:

```bash
mkdir -p ~/.config/systemd/user
cp config/systemd/sun-data-talent-catalog-sync.* ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now sun-data-talent-catalog-sync.timer
systemctl --user list-timers sun-data-talent-catalog-sync.timer
```

The same apply command can instead be invoked as the final successful step of
the DuckDB catalog pipeline. The timer is a reconciliation safety net: repeated
runs are safe and do not modify `product_access`, `talent_access`, or
`permission_grants`.

For future payment onboarding, the payment service should create or activate
the D1 user and write source-owned rows to `permission_grants`. It should not
edit DuckDB and should not use this catalog-sync command to grant access.

## Legacy Google Sheet permission import

This importer is retained only for controlled one-off migrations from the private
workbook. It is not scheduled and the workbook is no longer authoritative.
Cloudflare D1 remains the identity and authorization source of truth.

For direct Google Sheet access, create a Google service account (or use Google
Application Default Credentials), enable read-only Sheets access, and share the
private workbook with that identity as a viewer. Keep credential JSON outside the
repository and set:

```bash
export GOOGLE_APPLICATION_CREDENTIALS=/secure/path/google-permissions-reader.json
export PERMISSIONS_SPREADSHEET_ID=your-spreadsheet-id
```

Preview the exact user and talent counts without changing D1:

```bash
.venv/bin/python py_scripts/run/sync_cloudflare_permissions.py
```

After reviewing the preview, apply pending schema migrations and synchronize the
remote D1 snapshot:

```bash
.venv/bin/python py_scripts/run/sync_cloudflare_permissions.py --apply
```

Wrangler uses the authenticated session in the sibling
`sun_Data_analytics_apps` project. Run `npx wrangler login` there once, or use a
scoped `CLOUDFLARE_API_TOKEN` environment variable. Generated SQL contains client
emails only in a mode-`0600` temporary file under `/tmp`; the command removes it
after Wrangler finishes.

CSV exports can be used when Google credentials are not configured:

```bash
.venv/bin/python py_scripts/run/sync_cloudflare_permissions.py \
  --permissions-csv /path/permissions.csv \
  --talents-csv /path/talents.csv
```

Sheet rules:

- Use one active row per client and talent assignment.
- `client_email` must match the email used by Cloudflare Access.
- `delivery_group_id` or `talent_id` must resolve to an active row on `talents`.
- `product_id` is optional and defaults to `youtube-analytics`.
- `access_start_date` and `access_end_date` are optional and are enforced by the Worker.
- Active incomplete rows always block synchronization; inactive onboarding rows are ignored.
- Add alternate names such as `Teri` to the `aliases` column on `talents` when possible.
- A sync replaces only Google Sheet grants; manual and future payment-source grants remain intact.

## Notes

- `tasks/` was a temporary holding area and is no longer the canonical location.
- New Python work should be placed in `run/` or `lib/` rather than `tasks/`.

## Proxmox inference shutdown guard

`run/inference_shutdown_guard.py` is the host-side guard used by the R lifecycle
helper. It runs only as root on `pve-nlp`; its only power command is
`/usr/sbin/shutdown -h now`. The reusable implementation is in
`lib/inference_shutdown_guard.py`. It defaults to a dry run. Tests never issue
real power commands:

```bash
python3 -m unittest discover -s py_scripts/tests -p test_inference_shutdown_guard.py
```

The deployed CT 106 service installs `lib/inference_activity_coordinator.py`.
It atomically closes `/v1/*` admission and counts every admitted request through
response completion, including requests waiting for the model semaphore. The
Proxmox-side `run/inference_guard_adapter.py` reaches its loopback-only prepare
and release routes with `pct exec 106`. Health, process, and CPU checks are not
used as idle evidence. Each `with_inference_machine()` scope also holds a batch
reservation, so work between consecutive model requests remains visible.

### Service coordinator adapter contract

The root-owned config lives at `/etc/sun-data/inference-shutdown-guard.json` on
Proxmox. `prepare_command` and `release_command` are argument arrays with absolute
executables (no shell interpolation). They may use `pct exec 106 -- ...` to invoke
an installed coordinator inside the container. Both receive an additional unique
request ID as their last argument and must respond within five seconds.

Prepare must atomically stop all new inference admission and inspect running
requests, queued jobs, and batch reservations between requests from **all**
producers on this physical host. It must preserve the admission barrier until
explicit release or reboot, not expire it after a timeout. It returns exit zero
and JSON only when it has a complete observation, for example:

```json
{
  "protocol": 1,
  "request_id": "the supplied unique request ID",
  "ctid": 106,
  "coverage": "all_inference_work",
  "admission_closed": true,
  "drain_persistent": true,
  "active_requests": 0,
  "queued_jobs": 0,
  "active_batches": 0
}
```

All three counts must be integer zero. Missing fields, partial coverage,
stale request IDs, timeouts, malformed JSON, or nonzero counts block shutdown.
The coordinator protects other callers' reservations, including batches that
have not issued their next request yet. Callers using `with_inference_machine()`
register and release these reservations over container SSH. Other producers on
this physical host must use the same lifecycle scope to receive between-request
protection; direct HTTP requests remain protected while admitted.

Release receives the same request ID and must be idempotent, resume admission
only for that request's barrier, and prevent a delayed prepare with the same ID
from creating a new barrier after release. The guard attempts release after busy,
failed, and dry-run checks. If release fails, inspect the coordinator manually.
After any shutdown attempt, admission stays closed even if SSH or shutdown fails.

### Deployment after service integration is verified

Copy `py_scripts/lib/inference_shutdown_guard.py` and
`py_scripts/run/inference_shutdown_guard.py` to their corresponding paths beneath
`/opt/sun-data/py_scripts/` on Proxmox, preserving their relative layout. Install
the verified root-owned config with permissions `0600` in a root-owned directory.
Then check without powering off:

```bash
python3 /opt/sun-data/py_scripts/run/inference_shutdown_guard.py
```

Only after a successful integration test, configure the analytics caller:

```bash
export INFERENCE_MACHINE_SHUTDOWN_GUARD_COMMAND='python3 /opt/sun-data/py_scripts/run/inference_shutdown_guard.py'
```

The R helper passes the exact argument `shutdown -h now`, which enables execution.
The standalone CLI also supports `--execute`. Exit 0 means the dry run succeeded
or shutdown was accepted; 75 means busy, unverified, or inconclusive. A shutdown
attempt with uncertain/failing results returns 1 so R retains its reservation.
A host-wide nonblocking file lock prevents concurrent guards from racing. This
does not itself track service jobs; the coordinator provides that evidence.

## Talent lifecycle controls

The shared policy and atomic writer live in `lib/talent_lifecycle/`; read its
README for deployment, coverage, and limits. The internal admin dashboard uses
`run/talent_control.py`. Archive and processing pause are separate; removal is
a later explicitly scoped operation. No production switch is enabled by default.

## Local lakehouse connections

Use `py_scripts.lib.lakehouse_connection.connect_lakehouse(path)` with the
existing path resolver and a context manager. The default is read-only.
Only a conflicting file lock during a reader open triggers retries (100, 200
and 400 ms). A publisher must explicitly pass `read_only=False`. Writer
failures propagate immediately. The helper never repeats SQL or commits.
The ingestion repository still owns its separate schema initialization.
Run `.venv/bin/python -m unittest py_scripts.tests.test_lakehouse_connection`
to exercise independent readers against a temporary writer.

### PostgreSQL identity reads (opt-in)

Use `lib.lakehouse_connection.connect_postgres()` as a context manager
with Psycopg 3 and system libpq. Both repositories use the local socket
`/var/run/postgresql`, port 5432, database `talent_lakehouse`, and verify
the server peer is `postgres`. The default requests `sda_reader` with
read-only transactions. Only the dedicated OS writer can connect with
`read_only=False`. No fallback to a file occurs.

`talent_control_catalog.read_catalog(backend="postgresql")` reads the
three identity tables in one repeatable-read snapshot and rejects an
empty catalog. Never pass a file path with this option. The live bridge
still calls `read_catalog(database_path)` against DuckDB. Keep it there
until the existing identities are transferred and compared.

## Isolated service pilot

Run from the repository root. Use an isolated Python environment with DuckDB
2.0.1, an R library with duckdb 2.0.1 and the dashboard dependencies, and a
matching signed Quack extension. The standard workflow remains on its existing
versions. Load the extension in a separate environment with DuckDB's
`INSTALL quack` and pass the resulting extension file to the runner.

```bash
python -m py_scripts.run.check_quack_concurrency --extension "$QUACK_EXTENSION"
```

`lib/quack_pilot.py` copies the closed JohnnySuncakes fixture from the
configured Processed tree into private temporary storage and starts a
token-authenticated loopback owner on port 19495 (override with `--port`).
The second copy supplies a direct reference. The runner accepts no live
database path. The service and both copies last for one invocation.

`lib/quack_checks.py` starts independent R clients via Rscript and verifies
committed results from the owner and a Python client. During an uncommitted
subtitle deletion, the R writer starts a Python reader through
`connect_lakehouse()`. Only the runner's children receive `SDA_QUACK_PILOT_DB`.
The helper rejects other targets in this mode and never retries against disk. The R tests exercise
the Creator Dashboard and subtitle publisher. See
[the pilot client notes](../r_scripts/lib/duckdb/README.md) for constraints.
A failed check must stop the trial. Do not reuse its client credentials or
route scheduled jobs through it.

### Two-role authorization trial, 13 December 2026

The isolated command above starts a new loopback owner each time.
`lib/quack_access.py` registers authentication and authorization callbacks
before serving. It binds a server-generated session ID to a temporary
reader or trusted writer. Unknown sessions fail closed. There is no
disconnect callback, so after 1,024 sessions the oldest entry is evicted
and that client must reconnect. The owner disables external access and
locks settings before handing out credentials. Keep these settings out of
the project environment and production processes.

- `QREADER` permits only reviewed JohnnySuncakes queries, including Quack
  discovery, R metadata and explicit transaction commands. The R dashboard
  subprocess has no `QWRITER`. The separate publisher test has both for
  its writer and observer sessions. A trusted writer has broad SQL access.
- Long statements are pinned by SHA-256 of the complete SQL with quoted
  ISO dates replaced by `'DATE'`. Changes to SQL, driver discovery queries,
  talents or projections can cause denials. Review the full generated SQL
  against its maintained source on disposable data before changing pins.
  Never enroll statements from client traffic automatically.
- `verify_permissions()` checks post-COMMIT and post-ROLLBACK denials,
  reconnects, attached and stateless queries, invalid tokens, configuration,
  secrets and file access. Verify the positive catalog result and independent
  owner state. Require the full publisher, filters and recovery checks too.

On the 13 December synthetic run the authorization checks passed. During
publication, 7 and 30 day filters returned 1,618 and 5,531 rows in 362 and
129 ms. The instrumented publication took 1.469 s. Concurrent catalog commit
took 4 ms. The same-row edit failed as expected. After the interrupted
commit, recovery took 40 ms and offline capture with read-back took 106 ms.

**Experimental only.** The [DuckDB 2.0 security documentation](https://duckdb.org/docs/2.0/quack/security)
says connection-local Python functions cannot be used for callbacks.
The installed 2.0.1 build dispatched them in this trial. Treat this as
build-specific behavior. Require supported enforcement, process and file
isolation, and coverage of actual dashboard query variants before deployment.
No customer-level filtering is supplied by this test. Do not issue writer
credentials to fix a denied dashboard query.

### Reader policy decision, 13 December 2026

Keep the pilot restricted. On the isolated 2.0.1 build, the signed extension
exposed global hook settings and no native reader role. The documented SQL
macros cannot save a session's role at login. Authorization receives the
session ID and SQL, without the login token. Two listening ports alone
do not supply separate authorization policies.

The pilot now checks a second process cannot open the owned file, rejects
server listing and sequence advancement, and checks the sequence's first
value as owner. A new harmless AVG is deliberately denied too. As a separate
control, the owner parsed a nextval call as SELECT and advanced a sequence
twice. Reopening the disposable file showed last_value 2. Checking the
statement type alone would miss persistent changes. Keep the
[DuckDB isolation guidance](https://duckdb.org/docs/2.0/operations_manual/securing_duckdb/overview)
in scope even with external access disabled and settings locked.

Prefer a documented upstream role mechanism when available. A custom
extension would require review before development, including session
cleanup, checks on bound functions and views, packaging and regression
tests on upgrades. A login hook alone would leave the SQL problem open.
See the [deployment review](../r_scripts/lib/duckdb/README.md#deployment-review-13-december-2026).

### Ingestion compatibility, 14 December 2026

Analysis f1d46fc with local checks and Talent Repo 6fa7885, isolated 2.0.1.
To repeat, start `demo_service` inside `demo_files`. Create an empty
`main.frame_probe(id INTEGER, label VARCHAR)` on the disposable owner.
In a separate Talent Repo process attach the writer to an in-memory
client. Use a fresh session per trial and check the owner after close.
Do not open the production helper's default path or initialize schemas.

| Trial | Result |
|---|---|
| `connection.table_exists` for catalog.videos | `CONNECT remote` rejected bound parameters. `USE remote` returned true. |
| `tables.replace_keys` in a transaction, key id, two rows with Unicode, apostrophe and NULL | `CONNECT` rejected pandas registration. `USE` reached DELETE USING and failed with PlanDelete unimplemented. Cleanup raised a secondary aborted-transaction error. Both left zero rows. |

Changing the connection string alone cannot support ingestion. After
authorization review, test typed server-side staging in one writer session.
Require exact read-back, replacement, rollback, retry and schema version
checks before testing the mart and full reconciliation. The maintained
concurrency runner's catalog UPDATE only demonstrates contention.

### Synthetic recovery rehearsal, 13 December 2026

Commit 8fde0d4 extended f4041bf on bdc394d. That earlier pilot ran the post-COMMIT privilege probe, overlapping dashboard filters, a
catalog update, a conflicting delete and an owner crash. Its UNSAFE message showed
that the old shared token could write. The current trial requires denial.
The [caller inventory and reversal procedure](../r_scripts/lib/duckdb/README.md#deployment-review-13-december-2026)
apply to both repositories.

After the first owner exits, lib/quack_recovery.py starts one disposable
owner and races its termination against COMMIT. A fresh embedded connection
is allowed only after that process exits and pilot settings are cleared.
Compare both sentences, lineage and transaction marker. Retry only an exact
old state and skip an exact new state. Reject everything else. Three empty
fixture tables supply missing primary evidence sources. The runner invokes
talent_backup.capture offline and reopens its copy. It does not contact the
configured Restic repository.

In the measured synthetic run the Python open and queries took 263 and 6 ms.
Seven and thirty day lifecycle filters returned 1,618 and 5,531 rows in
375 and 123 ms. The instrumented publication took 1.468 s including probes.
The catalog commit took 4 ms. The competing edit raised TransactionException.
COMMIT raised IOException. Recovery found the old state, retried once and
skipped replay. Recovery took 41 ms and capture with read-back took 110 ms.
A separate private Restic init, backup and verified restore took 3.40 s.
Embedded 1.5.4 matched the restored 2.0.1 evidence, sentences and marker.
The final runner also confirmed both R and Python refused service loss.
This covers neither live storage compatibility nor live availability.

For a future owner deployment reserve the 00:30 UTC backup window.
Drain clients and stop the owner cleanly before the timer fires. Keep
the owner stopped through capture and check the service result before
resuming. The current job has no owner coordination. Never substitute a
remote reader for the local lock protecting dd. As of this review the
verified full point bad18c9d was manual and the first timer trigger was
still pending. Repeat the documented full recovery check before cutover.

## Daily talent backup

The analytics user timer `sun-data-backup.timer` starts a one-shot job at
00:30 UTC. User lingering is enabled. There is no catch-up during ingestion.
An offline host can miss a run. Check the age on Processing → Backups.
The systemd files live under `config/systemd/`. To install from the project root
on the configured host with an existing repository and credentials, run

```bash
cp config/systemd/sun-data-backup* ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now sun-data-backup.timer
systemctl --user list-timers sun-data-backup.timer
journalctl --user -u sun-data-backup.service -u sun-data-backup-alert.service
```

For a manual retry use `systemctl --user start --no-block sun-data-backup.service`.
Check the journal for the snapshot ID and terminal result. A manual start does
not prove the timer fired. A failed or deferred service triggers a local
journal alert, FAILED timestamp and dashboard update. Compare FAILED and SUCCESS
timestamps in `~/.local/state/sun-talent-backup/`. No external messages are sent.

`lib/talent_backup.py` holds a nonblocking file lock, checks worker state,
and copies databases under DuckDB reader locks. Immediately before lakehouse
capture it defers if a configured ingestion, classification or subtitle timer
is due within five minutes. A manually started writer can still conflict
during the copy. Retry deferred runs after the writer finishes. The primary copy uses a private
temporary directory on /tmp to limit contention on the system disk. Keep
space for the database plus 1 GiB there, 12 GiB under home and 35 GiB on
staging. The job checks the expected SMB mount and pinned repository. This
cannot verify the remote physical disk. Pause the timer before planned storage
changes. Never initialize a replacement in response to a missing mount.

`lib/backup_status.py` publishes operational metadata in
`Processed/Logs/talent-backup.json`. After a verified full restore, the
operator records its snapshot ID in the private state file `verified-full`.
Until then retention is previewed. After a successful full backup and
repository check the enabled policy retains seven daily, four weekly and
three monthly points per host for the talent tag. These periods can overlap.
Restic prunes unreferenced data and rechecks the repository. The separate
lakehouse tag is outside this expiration policy. Encryption does not prevent
a writer with share access from deleting the repository.

A failed worker with zero main and control PIDs and zero or unset task
count triggers a warning. Inspect the worker journal separately. Active
workers, DuckDB lock conflicts and WAL files still defer the backup.

### PostgreSQL recovery check

From the analysis repository, run
`.venv/bin/python -Bu -m py_scripts.run.backup_talent --postgres-check`
in a quiet window. This manual mode shares the backup lock, destination
checks and encrypted repository. It leaves the nightly full snapshot,
dashboard status and retention policy alone. The separate `postgres-check`
tag is outside automatic expiration. Record the snapshot ID from the log.

`lib/postgres_backup.py` uses PostgreSQL 17 local tools and the peer reader.
The custom dump and application table counts use one exported snapshot.
Restic restores that exact snapshot with verification. A short-lived server
on a private Unix socket restores schema, indexes and data and compares
all table counts. Allow 40 GiB free in the configured DataLake's Processed
directory for private temporary files. The temporary server and copies are
removed on normal exit. Inspect interrupted runs before retrying.

The restore check skips ownership and grants. Recovery on a replacement
host also requires the Talent Repo PostgreSQL role and peer setup, storage
configuration and a permissions check. Never restore over the live cluster.
The daily full backup calls the same PostgreSQL capture before upload.
It stages `talent_lakehouse.dump` and `postgres-counts.json` in a private
`Processed/pg-backup-<random>/` directory on the DataLake. Keep at least
15 GiB free there. The directory is included by the existing Processed
source and removed locally after upload. A capture failure aborts the full
job before upload and retention. The daily job does not start a restore
server. DuckDB and PostgreSQL have independent capture times.

The full restore verifier reads `postgres_directory` from the DuckDB
evidence file and requires both PostgreSQL files at the recorded location.
It runs the isolated database check before comparing DuckDB and raw data.
Use a trusted snapshot and a private local restore destination with room
for the full restore plus the uncompressed database and indexes. A legacy
snapshot without that field reports that PostgreSQL was outside its scope.

### Foreground backup and recovery

Append `--lakehouse-only` for a standalone unified DuckDB snapshot tagged
`lakehouse`. This omits all other databases, files and configuration. The
default full snapshot uses the separate `talent` tag.

From the repository root in a quiet window (suggested 00:30 UTC), run
`.venv/bin/python -B -m py_scripts.run.backup_talent`. Keep the terminal open.
The foreground runner uses `lib/talent_backup.py` and Debian Restic 0.18.0
installed at `.venv/bin/restic`. It checks the analytics machine's CIFS mount
and repository identity. It cannot verify the Pi's physical backing disk.
Busy workers, locks, WAL files and failed checks require investigation or a
later retry. Never delete a WAL to enable capture.

The existing repository requires its original password under
`~/.local/state/sun-talent-backup/password`. Store a separate secure copy
outside this machine. The encrypted snapshot includes both local project
config directories and environment files, Talent_data, Processed, Company_data
and Reports. It skips control locks, authorization URL logs and live DuckDB
files. Read-locked database copies appear under the snapshot's temporary
`sun-talent-backup/<random>/` or `tmp/talent-db-<random>/` tree, under
`Talent_data/Data_lakehouse/` for the primary database. The first full
snapshot used the former location for all databases.
Other files are read during transfer without a cross-file transaction.
External credential stores, cloud state and CT 106 are outside this backup.

Record the successful snapshot ID. A partial run may also create a snapshot.
Use that confirmed ID for recovery into a new private location with ample space.

```bash
export RESTIC_REPOSITORY=/mnt/staging/backup/talent-restic
export RESTIC_PASSWORD_FILE="$HOME/.local/state/sun-talent-backup/password"
export GODEBUG=asyncpreemptoff=1
.venv/bin/restic snapshots
.venv/bin/restic check --read-data
dest=$(mktemp -d "$HOME/talent-restore.XXXXXXXX")
.venv/bin/restic restore "${SNAPSHOT_ID:?set the checked ID}" --verify --target "$dest"
# Full snapshots only
.venv/bin/python -B -m py_scripts.run.verify_talent_restore "$dest"
```

Reconcile the isolated database copies with their matching paths only in
the restore tree. Verify raw checksums and database evidence before recovery.
`lib/backup_evidence.py` compares five table schemas and counts plus three
latest timestamps to the evidence recorded during the locked capture.
Raw verification compares SHA-256 by path with the current raw_data,
Chat/Original and Subtitles/Original trees including failure logs. Investigate
differences from later ingestion separately. Restores contain sensitive data.
Keep them private and never overwrite production during validation.

## Nightly admin monitor

The user timer in `config/systemd/sun-data-pipeline-status.timer` calls
`py_scripts.run.pipeline_status` about every 30 seconds. Its library reads
systemd times and outcomes with no ingestion or database privileges. It
atomically replaces `Processed/Logs/talent-host.json` beside the configured
talent root. Version 1 includes epoch seconds, timer state and stage results.
Successful parent completion confirms required commands even when systemd
unloads individual units. GPU handoff is independent. Verify the timer with
`systemctl --user status sun-data-pipeline-status.timer`. The Talent Repo owns
the separate per-channel collection snapshot. Both feed Processing → Pipeline.

### Research Studio hardware tile

The local apps preview invokes `.venv/bin/python -m py_scripts.run.nlp_hardware status`
from this checkout. The separate `wake` action sends a real packet using
`model_training/nlp_startup.py` and INFERENCE_MACHINE_MAC. Reading status never
wakes a machine. `lib/nlp_status.py` sends one self-contained Python sampler over
strict SSH to the verified pve-nlp host. The sampler includes its own imports and
helpers because the remote Python interpreter runs without this checkout.
It samples CPU for one second, lists up to five processes consuming at least 5%
of one core, then queries NVIDIA utilization, free memory and up to eight compute
processes per GPU. Labels are executable, script or module names, not job IDs.
No arguments, paths, or user identities appear in the report. Unavailable SSH,
missing GPU data and an empty process list do not establish idle capacity.

For the hosted Worker, the authenticated CT 104 bridge uses two fixed routes.
GET /v1/hardware/proxmox-nlp/status opens a group-restricted systemd socket.
The socket runs only the fixed status command under the analytics account.
POST /v1/hardware/proxmox-nlp/wake takes no body and limits successful sends to
one per 30 seconds. Set INFERENCE_MACHINE_MAC in the root-only bridge environment
file /etc/sun-data/talent-control-bridge.env using the same target as the local
configuration. Keep the checkout .env and SSH keys inaccessible to the bridge.
After verifying the service paths on CT 104, install from the checkout root.

```sh
sudo install -m 0644 config/systemd/sun-data-nlp-status.socket config/systemd/sun-data-nlp-status@.service /etc/systemd/system/
sudo systemctl daemon-reload
sudo systemctl enable --now sun-data-nlp-status.socket
sudo systemctl restart sun-data-talent-control-bridge.service
```

Verify the status report through the administrator tile after Worker deployment.
Check that a user without administrator access cannot fetch it. Test waking only
during a planned offline window, then confirm SSH separately. The tile never
starts CT 106, reserves GPUs or changes shutdown policy.
