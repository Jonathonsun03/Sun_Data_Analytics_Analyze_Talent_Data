# Lakehouse connections and the isolated service pilot

The maintained embedded entrypoints are `talent_lakehouse_db_path()` and
`duckdb_connect()` in `db_connect.R`. Batch classification uses `duckdb_batch_connect()` to wait for the refresh marker and retry opening a busy file. The dashboard uses
`dashboard_connect_reader()`. Production publishers still open the local file.
Run the [Python pilot](../../../py_scripts/README.md#isolated-service-pilot)
to exercise the alternative path without opening the live lakehouse.

## Quack 2.0.1 checks

The Python owner gives the dashboard only a temporary reader credential
and starts the attached writer check separately. See the
[two-role trial](../../../py_scripts/README.md#two-role-authorization-trial-13-december-2026)
for the server policy and limitations. The runner sets `SDA_QUACK_PILOT_DB` to the temporary
path. Both the dashboard reader and subtitle writer use `duckdb_connect()`,
which loads `quack_client.R` only for that pilot.
A different requested path fails closed. No client configuration belongs
in the repository environment file.

- `quack_client()` returns a separate in-memory DBI client. The pilot uses
  attached mode for R frame transfer tests. Server-side SQL via CONNECT
  handles the publisher's checkpoint upsert. The client quotes scalar
  parameters with DBI before remote preparation. Vector binding is unsupported.
- `subtitle_sentence_publish.R` retains the original publisher and transaction.
  Only the pilot uses typed temporary tables for sentence and checkpoint
  frames in place of local registrations. Test read-back uses a fresh
  connection so it sees new schemas. The fixture exercises two sentences,
  one checkpoint and a repeated publication. It does not benchmark full tracks.
- `test_quack_dashboard.R` compares the latest, audience and lifecycle inputs
  and complete analytics history with a separate direct copy. It tests
  a denied insert, concurrent appends, rollback and uncommitted visibility.
  `test_subtitle_sentence_publish.R` also checks that an independent reader
  sees the last publication while a delete is pending and verifies rollback.
- The R 2.0.1 driver can warn about numeric coercion in `duckdb_post_execute`
  when calculating affected rows from the first result column under CONNECT.
  Keep warnings visible and check values against direct reads. Do not rely on
  affected-row counts from that path.
- Quack does not support READ_ONLY on ATTACH in this build. A server-side
  read-only transaction protects just that transaction. The dashboard test
  now commits it before checking that the owner denies INSERT. Require a
  successful fresh read as well. DBI::dbExistsTable can turn a denied
  DESCRIBE into FALSE, making a published result look empty. Check exact
  expected rows on fixtures and review metadata permissions after SQL changes.

Recheck the normal embedded path with
`Rscript --vanilla r_scripts/tests/test_duckdb_concurrency.R` and
`Rscript --vanilla r_scripts/tests/test_subtitle_sentence_publish.R`.

The replacement test also transfers 1,551 generated rows in 16 batches,
checks Unicode text and lineage lists, then disconnects without committing.
A fresh reader checks the original sentences and the owner retries a delete
inside a rolled-back transaction. The separate Python crash check covers owner loss during COMMIT.
Power loss remains untested.

## Deployment review, 13 December 2026

Synthetic tests in 8fde0d4 passed with the known R coercion warnings.
See the [timings and recovery limits](../../../py_scripts/README.md#synthetic-recovery-rehearsal-13-december-2026).
Keep production embedded. The original 2.0.1 pilot used quack_check_token and
quack_nop_authorization. The Python reader ended its read-only transaction,
inserted a sentinel and the owner saw it. This deliberate negative control
disqualifies the credential. The [Quack security guidance](https://duckdb.org/docs/2.0/quack/security)
also warns against SQL prefix checks. Keep existing private access and
exclusive writer windows until a server policy binds separate identities to
permissions. Require denied writes after COMMIT, ROLLBACK and reconnect,
including through attached and server SQL, and deny filesystem, configuration
and credential access. Isolate the owner account and file from clients.
Loopback alone does not enforce roles. No live service setting exists here.

### Callers sharing the configured file

Checked against f4041bf and GitHub main bdc394d. The backup job adds a direct
reader. Data Admin backup status reads JSON. Both repositories resolve the
same Talent_data/Data_lakehouse/talent_lakehouse.duckdb on this machine.

- Switch together through one private owner only after approval. Dashboard
  creator, individual video, portfolio, company and admin loaders use
  dashboard_connect_reader. Reopen for each refresh. Subtitle backfill uses
  subtitle_backfill_with_connection and duckdb_connect for inventory, status
  and publication. Keep model work and external requests outside transactions.
  Keep collection coordination and existing hours. Include scheduled title
  classification and state, qualitative and viewer activity publishers, R
  imports and audits, Python control catalog, training source and D1 sync.
- Talent Repo refactor at 6fa7885 has a separate lakehouse/connection.py.
  Catalog, analytics, chat, subtitles, reconciliation, mart and backfills
  must use the same owner or stay offline. Keep schema initialization and
  migrations offline. The synthetic catalog UPDATE tests contention only.
  The current ingestion adapter cannot transfer registered frames unchanged.
  See the [isolated compatibility checks](../../../py_scripts/README.md#ingestion-compatibility-14-december-2026).
- Reserve an exclusive offline window for direct ENA precoding (despite
  its classifications helper name), variance_numbers, both test_unified_db
  notebooks, tag normalization review, CP13 baseline, ad hoc clients,
  maintenance, migrations and backup capture. Stop the owner first.
  Separate legacy databases, stream_summaries.duckdb, in-memory subtitle
  processing and the demo are outside this lock unless paths are overridden.

### Proposed connection contract (inactive)

The [reader policy review](../../../py_scripts/README.md#reader-policy-decision-13-december-2026)
blocks application migration. Keep embedded access today. For review,
use the same explicit mode (`SDA_LAKEHOUSE_MODE=embedded|service`),
loopback endpoint (`SDA_LAKEHOUSE_ENDPOINT`) and protected credential
file reference (`SDA_LAKEHOUSE_CREDENTIAL_FILE`) in both repositories.
These names are proposals and have no effect yet. Keep one helper per
language in each repository that uses it. Preserve existing read_only
arguments. Give each process only its required role and keep dashboard
customer checks in place. Reject unknown modes, wrong targets, missing
credentials, role mismatches and connection failures before any file open.
Restrict file and WAL access to the owner and offline operator.

Pin compatible owner, signed extension, Python and R clients together.
Require passing Talent Repo schema checks and transactional frame replacement.
Move its automatic migrations into the exclusive window before switching.
Use the same window for the daily backup. Drain and stop the owner before
capture, confirm the protected copy is complete before resuming and
verify the final Restic result separately. Until a capture completion
signal is rehearsed, budget the full job for downtime.

### Proposed switch and reversal

1. Require operator approval, a successful scheduled full backup, fresh
   verified restore and both-version checks on a private copy. Resolve
   independent password recovery. Rehearse every online adapter with pinned
   clients and enforced roles. Refuse missing credentials or service failures.
2. Hold new requests and jobs, drain writers and dashboard sessions and
   confirm no file holders or pending WAL recovery. Preserve configuration.
   Start one loopback owner. Switch all online clients together, leaving
   offline callers disabled. Smoke-test permissions and reads before writes.
3. During actual morning publication measure opens and filter times. Check
   previous complete values during replacement, exact new text, keys,
   checkpoint and run after commit, and no lock or permission errors.
   Downtime covers drain through smoke tests and each offline capture.
   Duration is unmeasured. No live overlap has been verified.
4. On failure freeze writes, drain clients, stop the owner and preserve file
   and WAL together. Recover with the writing version on a private copy.
   Compare text, lineage, checkpoint and run before retrying an absent change.
   Never replay an uncertain commit blindly. Verify old-version compatibility
   before restoring embedded settings together. If incompatible stay offline,
   restore separately and reconcile later writes. Never overwrite the sole copy.

## PostgreSQL viewer refresh

The existing `r_scripts/run/publish_viewer_activity.R` keeps its DuckDB
default. The nightly wrapper passes no flags. Use one explicit flag for
PostgreSQL from the root of the analytics checkout.

| Flag | Identity and effect |
| --- | --- |
| `--postgres-preview` | Local reader. Compute the whole batch and discard the private database. |
| `--postgres-rollback` | Protected writer. Check the four counts inside the transaction and force rollback. |
| `--postgres-apply` | Protected writer. Also requires `VIEWER_ACTIVITY_PUBLISH_DRY_RUN=false`. Commit all four tables and the completed run together. |

`viewer_activity_postgres.R` reads one repeatable snapshot in chunks,
staging only the needed columns under a private temporary directory in
Processed. It calls the maintained DuckDB calculation with the existing
company mapping. On the first publication the worker needs read-only
access to the configured DuckDB for frozen activity and profiles of
paused talents and their run records. Later batches reuse frozen rows
from PostgreSQL. The writer returns BIGINT counts as integer64. Staging
passes them as decimal strings into typed DuckDB columns to prevent
bit reinterpretation and zero denominators. Validate repeat publications
with the writer rollback check since the preview reader returns numeric counts.
Changed pause controls abort the batch.
`viewer_activity_output.R` owns the writer connection, array conversion,
COPY and count checks. The transaction advisory lock serializes publishers.
Preview and rollback both require space for the calculation. Rollback also
generates PostgreSQL write traffic and WAL.

Apply the ingestion repository's PostgreSQL migrations 006 and 007 before
the writer check. Deploy a reviewed, protected R checkout with its mapping,
R libraries including RPostgres, and configured DataLake and control paths
to the local writer account. Set `TALENT_LOAD_REPO_ENV=false` for that
account. Provide private scratch space under Processed. Keep the interactive
user's home, .env and R library outside the protected runtime. Do not use
the existing Python writer service to run an editable R checkout.

Check the rollback log for all four relations and unchanged prior counts.
After apply, compare the four counts through the reader, check frozen rows
and confirm the new run in ops.pipeline_runs before enabling community
reads. A failed transaction leaves the previous publication intact.
