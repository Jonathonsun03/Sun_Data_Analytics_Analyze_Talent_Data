"""Extract typed deltas in a private DuckDB, then run canonical R validation."""
import re
import shutil

import duckdb

from .protocol import KEYS, NAMES, TABLES, adapter, read, require


def _verify_changes(con, name, table, key):
    # Attempts and completed run history are immutable. Checkpoint updates and
    # replacement sentences are permitted only through a new validated attempt.
    if name in ("attempts", "runs"):
        require(not con.execute(f"FROM baseline.{table} EXCEPT FROM incoming").fetchone())
    require(not con.execute(
        f"SELECT 1 FROM incoming GROUP BY {key} HAVING {key} IS NULL OR count(*) > 1"
    ).fetchone())
    con.execute(f"CREATE TABLE {name} AS FROM incoming EXCEPT FROM baseline.{table}")


def _extract(work, job):
    with duckdb.connect(str(work / "delta.duckdb"), config={
        "threads": 2, "memory_limit": "768MB", "max_temp_directory_size": "512MB",
        "autoinstall_known_extensions": False, "autoload_known_extensions": False,
    }) as con:
        con.execute("LOAD parquet")
        snapshot = job / "snapshot.duckdb"
        con.execute("ATTACH '" + str(snapshot).replace("'", "''") + "' AS baseline (READ_ONLY)")
        con.execute("SET allowed_directories = ?", [[str(work) + "/"]])
        con.execute("SET enable_external_access=false")
        for i, (name, table, key) in enumerate(zip(NAMES, TABLES, KEYS), 1):
            con.execute("CREATE OR REPLACE TEMP TABLE incoming AS FROM read_parquet(?, hive_partitioning=false)",
                        [str(work / f"{i}.parquet")])
            columns = lambda t: [row[:2] for row in con.execute("DESCRIBE " + t).fetchall()]
            require(columns("incoming") == columns("baseline." + table))
            _verify_changes(con, name, table, key)
        return _lineage(con, job)


def _lineage(con, job):
    m = read(job / "track.json")
    fields = ("video_id", "talent_code", "language", "track_type", "scope", "pipeline")
    for name in NAMES[:3]:
        require(not con.execute(f"""SELECT 1 FROM {name} WHERE
            (video_id,talent_code,subtitle_language,subtitle_track_type,source_scope,pipeline_version)
            IS DISTINCT FROM (?,?,?,?,?,?)""", [m[k] for k in fields]).fetchone())
    require(not con.execute("""SELECT 1 FROM sentences WHERE channel_id IS DISTINCT FROM ?
        OR source_checksum_sha256 != ? OR NOT timestamps_approximate
        OR timestamp_method != 'block_word_proportion'""",
        [m["channel_id"], m["source_sha256"]]).fetchone())
    require(not con.execute("""SELECT 1 FROM blocks WHERE attempt_count NOT BETWEEN 1 AND 3
        OR completed_at IS NULL OR punctuation_model IS NULL OR punctuated_text IS NULL""").fetchone())
    require(not con.execute("""SELECT 1 FROM runs WHERE completed_at IS NULL OR completed_at < started_at
        OR status NOT IN ('completed','cancelled','failed')""").fetchone())
    count = lambda name: con.execute("SELECT count(*) FROM " + name).fetchone()[0]
    n, b, a, r = map(count, NAMES)
    if not a:
        require(not (n or b or r))
        return {}
    require(a == 1)
    result = con.execute("FROM attempts")
    row = dict(zip([col[0] for col in result.description], result.fetchone()))
    batch = row["batch_pipeline_run_id"]
    require(row["candidate_position"] == 1 and row["raw_rows"] == m["rows"])
    require(re.fullmatch("[a-f0-9]{64}", row["attempt_id"]))
    require(row["completed_at"] and row["completed_at"] >= row["started_at"])
    require(re.fullmatch(r"subtitle_backfill_\d{8}T\d{6}\.\d{6}_[a-f0-9]{12}", batch))
    runs = {k: (name, status) for k, name, status in con.execute(
        "SELECT pipeline_run_id,pipeline_name,status FROM runs").fetchall()}
    require(runs[batch][0] == "subtitle_sentence_backfill")
    pub = row["publication_pipeline_run_id"]
    if n:
        require(row["status"] == "published" and row["sentences"] == n and row["blocks"] == b)
        require(r == 2 and runs[batch][1] == "completed")
        require(0 <= row["reused_blocks"] <= b and row["requested_blocks"] >= 0)
        require(not con.execute("""SELECT 1 FROM sentences WHERE pipeline_run_id != ?
            OR coalesce(array_length(source_subtitle_unit_keys),0)=0""", [pub]).fetchone())
        require(re.fullmatch(r"subtitle_sentences_\d{8}T\d{6}\.\d{6}_[a-f0-9]{12}", pub))
        require(runs[pub] == ("subtitle_sentence_reconstruction", "completed"))
    else:
        require(not pub and row["status"] == "failed" and r == 1)
        require(runs[batch][1] in ("failed", "cancelled"))
    require(not con.execute("SELECT 1 FROM blocks WHERE pipeline_run_id != ?", [pub or batch]).fetchone())
    return dict(batch=batch, pub=pub, count=n, attempt=row["attempt_id"])


def validate(work, job, code):
    change = _extract(work, job)
    if not change:
        require(code != 0)
        return {}
    require(code != 125 and bool(change["pub"]) == (code == 0))
    shutil.copyfile(job / "snapshot.duckdb", work / "snapshot.duckdb")
    shutil.copyfile(job / "track.json", work / "track.json")
    adapter("validate", work)
    return change
