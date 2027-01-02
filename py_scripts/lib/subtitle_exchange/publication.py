"""Scoped, idempotent import and acknowledgement of a verified reconstruction."""
import hashlib
import os
from pathlib import Path
import subprocess
import time
import duckdb
from .protocol import TABLES, KEYS, read, require, write

FILTER = "video_id=? AND subtitle_language=? AND subtitle_track_type=?"
WATCH = Path("/run/user") / str(os.getuid()) / "sda-subtitle-publication"


def identity(m):
    return [m["video_id"], m["language"], m["track_type"]]


def fingerprint(con, m, table="text.subtitle_units", key="subtitle_unit_key"):
    # The table names and projections are server constants. Ignore ingestion
    # timestamps when an unchanged track is reloaded.
    values = ("subtitle_unit_key,video_id,channel_id,talent_code,sequence_number,"
              "subtitle_start,subtitle_end,subtitle_text,subtitle_language,subtitle_track_type"
              if table == "text.subtitle_units" else "*")
    rows = con.execute(f"SELECT {values} FROM {table} WHERE {FILTER} ORDER BY {key}",
                       identity(m)).fetchall()
    return hashlib.sha256(repr(rows).encode()).hexdigest()


def baseline(con, m):
    return [fingerprint(con, m)] + [
        fingerprint(con, m, t, k) for t, k in zip(TABLES[:3], KEYS[:3])
    ]


def available():
    return subprocess.run(["systemctl", "is-active", "--quiet", "sda-subtitle-publication.path"],
                          timeout=4).returncode == 0


def _apply(con, m, change):
    con.execute("INSERT INTO ops.pipeline_runs SELECT * FROM incoming.runs")
    con.execute("INSERT INTO ops.subtitle_backfill_attempts SELECT * FROM incoming.attempts")
    if change["pub"]:
        con.execute(f"DELETE FROM text.subtitle_sentence_units WHERE {FILTER} AND source_scope=?",
                    identity(m) + [m["scope"]])
        con.execute("INSERT INTO text.subtitle_sentence_units SELECT * FROM incoming.sentences")
    # A partial attempt cannot replace a previously completed block.
    condition = "" if change["pub"] else "WHERE old.status != 'complete'"
    con.execute(f"""INSERT INTO ops.subtitle_reconstruction_blocks AS old
        SELECT * FROM incoming.blocks
        ON CONFLICT (reconstruction_block_key) DO UPDATE SET
        punctuated_text=excluded.punctuated_text, punctuation_model=excluded.punctuation_model,
        status=excluded.status, attempt_count=greatest(old.attempt_count,excluded.attempt_count),
        error_summary=excluded.error_summary, pipeline_run_id=excluded.pipeline_run_id,
        updated_at=excluded.updated_at, completed_at=excluded.completed_at {condition}""")


def commit(database, job, work, change, can_publish):
    """Crash recovery uses the immutable attempt and its run in the same transaction."""
    m = read(job / "track.json")
    with duckdb.connect(str(database), config={"threads": 2}) as con:
        path = str(work / "delta.duckdb").replace("'", "''")
        con.execute(f"ATTACH '{path}' AS incoming (READ_ONLY)")
        con.execute("BEGIN")
        previous = con.execute("""SELECT batch_pipeline_run_id,publication_pipeline_run_id,status
            FROM ops.subtitle_backfill_attempts WHERE attempt_id=?""", [change["attempt"]]).fetchone()
        if previous:
            require(previous == (change["batch"], change["pub"],
                                 "published" if change["pub"] else "failed"))
            require(not con.execute("""FROM incoming.attempts EXCEPT
                FROM ops.subtitle_backfill_attempts WHERE attempt_id=?""", [change["attempt"]]).fetchone())
        else:
            if baseline(con, m) != read(job / "baseline.json") or not can_publish():
                con.rollback()
                return "superseded"
            _apply(con, m, change)
            if not can_publish():
                con.rollback()
                return "superseded"
        con.commit()
    return "committed" if change["pub"] else "checkpointed"


def pg_matches(database, m, change):
    query = """SELECT sentence_unit_key FROM text.subtitle_sentence_units
        WHERE video_id=? AND pipeline_run_id=? AND source_scope='full_track'"""
    with duckdb.connect(str(database), read_only=True) as con:
        keys = con.execute(query, [m["video_id"], change["pub"]]).fetchall()
    require(len(keys) == change["count"] and len(keys) > 0)
    # psql receives only fixed SQL and validated, quoted literal variables.
    rows = subprocess.check_output([
        "/usr/bin/psql", "-XqAtw", "-h", "/var/run/postgresql", "-U", "sda_reader",
        "-d", "talent_lakehouse", "-v", "ON_ERROR_STOP=1", "-v", "vid=" + m["video_id"],
        "-v", "pub=" + change["pub"]],
        input=query.replace("?", ":'vid'", 1).replace("?", ":'pub'") + ";\n",
        text=True, timeout=8, stderr=subprocess.DEVNULL)
    return sorted(rows.splitlines()) == sorted(k for k, in keys)


def reconcile(database, m, change):
    if pg_matches(database, m, change):
        return
    require(available())
    write(WATCH, m["video_id"])
    for _ in range(12):
        time.sleep(3)
        if pg_matches(database, m, change):
            return
    raise TimeoutError("Awaiting protected publisher")
