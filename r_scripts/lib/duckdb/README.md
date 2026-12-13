# Lakehouse connections and the isolated service pilot

The maintained embedded entrypoints are `talent_lakehouse_db_path()` and
`duckdb_connect()` in `db_connect.R`. The dashboard uses
`dashboard_connect_reader()`. Production publishers still open the local file.
Run the [Python pilot](../../../py_scripts/README.md#isolated-service-pilot)
to exercise the alternative path without opening the live lakehouse.

## Quack 2.0.1 checks

The Python owner passes a loopback port, one temporary token and a signed
extension location to its R children. The runner sets `SDA_QUACK_PILOT_DB` to the temporary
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
  read-only transaction rejects accidental writes until it ends. The token
  still grants broader access. Do not expose the pilot to clients. Production
  requires independent enforcement, recovery testing and coordinated migration
  of ingestion and other direct callers.

Recheck the normal embedded path with
`Rscript --vanilla r_scripts/tests/test_duckdb_concurrency.R` and
`Rscript --vanilla r_scripts/tests/test_subtitle_sentence_publish.R`.

The replacement test also transfers 1,551 generated rows in 16 batches,
checks Unicode text and lineage lists, then disconnects without committing.
A fresh reader checks the original sentences and the owner retries a delete
inside a rolled-back transaction. This covers client disconnect, not power
loss or a server crash.
