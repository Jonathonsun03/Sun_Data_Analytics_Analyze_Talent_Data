"""Cross-process assertions for the disposable Quack service."""

import os
import subprocess
import sys
from time import monotonic
from unittest.mock import patch

from py_scripts.lib.lakehouse_connection import connect_lakehouse


def run_client(settings, script, *args):
    env = {**os.environ, **settings, "TZ": "UTC"}
    if script == "test_quack_dashboard" and "--writer" not in args:
        env.pop("QWRITER", None)
    result = subprocess.run(
        ["Rscript", "--vanilla", f"r_scripts/tests/{script}.R", *args],
        env=env,
        text=True, capture_output=True, timeout=120,
    )
    output = result.stdout + result.stderr
    for key in ("QREADER", "QWRITER"):
        output = output.replace(settings[key], "[redacted]")
    if result.returncode:
        raise RuntimeError(output)
    print(output.strip())


def expect_denied(client, sql, params=None):
    import duckdb

    try:
        client.execute(sql, params)
    except duckdb.Error as error:
        if "Authorization failed" not in str(error):
            raise AssertionError("Expected a server authorization denial") from None
    else:
        raise AssertionError("Reader received unexpected permission")


def verify_exclusive_owner(db):
    # A second connection in this process could reuse the same DuckDB instance.
    subprocess.run(
        [sys.executable, "-c", """
import duckdb
import sys
try:
    duckdb.connect(sys.argv[1]).close()
except duckdb.IOException as error:
    if "conflicting lock" not in str(error).lower():
        raise
else:
    raise AssertionError("Second process opened the service-owned file")
""", str(db)],
        check=True, timeout=15,
    )
    print("Independent direct opener rejected by the file lock.")


def verify_permissions(settings, db):
    import duckdb

    with patch.dict(os.environ, settings):
        # A successful query after denial rules out a broken connection.
        for end in ("COMMIT", "ROLLBACK"):
            with connect_lakehouse(db) as reader:
                reader.execute(end)
                for sql in (
                    "INSERT INTO main.pilot_tx VALUES (4)",
                    "UPDATE main.pilot_tx SET i=7",
                    "DELETE FROM main.pilot_tx",
                    "CREATE TABLE should_fail(i INTEGER)",
                    "SET GLOBAL threads=3",
                    "SELECT * FROM duckdb_secrets()",
                    "SELECT * FROM quack_server_list()",
                    "SELECT nextval('main.pilot_sequence')",
                    "SELECT avg(i) FROM main.pilot_tx",
                    "SELECT * FROM read_text('missing-pilot-input')",
                ):
                    expect_denied(reader, sql)
                if reader.execute("SELECT count(*) FROM catalog.videos").fetchone() != (180,):
                    raise AssertionError("Reader lost catalog access")

        with duckdb.connect(":memory:") as client:
            client.execute("LOAD '" + settings["QEXT"].replace("'", "''") + "'")
            uri = "quack:127.0.0.1:" + settings["QPORT"]
            try:
                client.execute(f"ATTACH '{uri}' AS remote (TOKEN '{settings['QREADER']}')")
            except duckdb.Error:
                raise AssertionError("Reader attachment failed") from None
            expect_denied(client, "INSERT INTO remote.main.pilot_tx VALUES (4)")
            statement = f"SELECT * FROM quack_query('{uri}', ?, token=?)"
            params = ["SELECT count(*) FROM catalog.videos", settings["QREADER"]]
            if client.execute(statement, params).fetchone() != (180,):
                raise AssertionError("Stateless reader lost catalog access")
            expect_denied(client, statement, ["INSERT INTO main.pilot_tx VALUES (4)", settings["QREADER"]])

        with patch.dict(os.environ, QREADER="0" * 48):
            try:
                with connect_lakehouse(db):
                    raise AssertionError("Invalid credential accepted")
            except RuntimeError as error:
                if "Could not attach" not in str(error):
                    raise
    print("Reader denied after COMMIT, ROLLBACK, reconnect, attached and stateless use. Invalid token rejected.")


def verify_service(owner, settings, db):
    settings = dict(settings, SDA_QUACK_PILOT_DB=str(db), PILOT_PYTHON=sys.executable)
    owner.execute("CREATE TABLE main.pilot_tx (i INTEGER PRIMARY KEY)")
    verify_exclusive_owner(db)
    owner.execute("CREATE SEQUENCE main.pilot_sequence")
    verify_permissions(settings, db)
    if owner.execute("SELECT nextval('main.pilot_sequence')").fetchone() != (1,):
        raise AssertionError("Reader advanced persistent sequence state")
    if owner.execute("FROM main.pilot_tx").fetchall():
        raise AssertionError("Unauthorized write persisted")
    owner.execute("BEGIN")
    try:
        owner.execute("INSERT INTO main.pilot_tx VALUES (1)")
        run_client(settings, "test_quack_dashboard", str(db), "--writer")
        run_client(settings, "test_quack_dashboard", str(db))
    except BaseException:
        owner.execute("ROLLBACK")
        raise
    owner.execute("COMMIT")
    run_client(settings, "test_subtitle_sentence_publish", "--quack-pilot")
    if owner.execute("FROM main.pilot_tx ORDER BY i").fetchall() != [(1,), (3,)]:
        raise AssertionError("Remote rollback or concurrent insert did not persist correctly")
    result = owner.execute("""
        SELECT (SELECT count(*) FROM text.subtitle_sentence_units),
               (SELECT count(*) FROM ops.subtitle_reconstruction_blocks),
               (SELECT count(*) FROM ops.pipeline_runs WHERE status='completed')
    """).fetchone()
    if owner.execute("SELECT count(*) FROM catalog.videos WHERE title='Synthetic ingestion'").fetchone() != (1,):
        raise AssertionError("Concurrent catalog change lost")
    if result != (2, 1, 3):
        raise AssertionError(f"Unexpected sentence, checkpoint and completed run counts: {result}")
    owner.execute("BEGIN")
    try:
        owner.execute("DELETE FROM text.subtitle_sentence_units WHERE video_id = 'video-1'")
    finally:
        owner.execute("ROLLBACK")
    print("Owner confirmed rollback, concurrent commits and idempotent subtitle publication.")


if __name__ == "__main__":
    # Invoked while the R publisher holds a pending delete.
    if not os.environ.get("SDA_QUACK_PILOT_DB"):
        raise ValueError("Missing isolated pilot path")
    start = monotonic()
    with connect_lakehouse(os.environ["SDA_QUACK_PILOT_DB"]) as reader:
        opened = monotonic()
        count = reader.execute("SELECT count(*) FROM text.subtitle_sentence_units").fetchone()
        videos = reader.execute("SELECT count(*) FROM catalog.videos").fetchone()
        values = reader.execute("SELECT i FROM main.pilot_tx ORDER BY i").fetchall()
        if values != [(1,), (3,)]:
            raise AssertionError("Python reader saw incorrect committed transactions")
        if count != (2,) or videos != (180,):
            raise AssertionError(f"Unexpected committed rows: {count}, {videos}")
        print(f"Python read 2 sentences and 180 videos. Open {opened-start:.3f}s, queries {monotonic()-opened:.3f}s")
    if sys.argv[1:] == ["ingest"]:
        import duckdb

        with connect_lakehouse(os.environ["SDA_QUACK_PILOT_DB"], read_only=False) as writer:
            start = monotonic()
            writer.execute("""
                UPDATE catalog.videos SET title = 'Synthetic ingestion'
                WHERE video_id = (SELECT min(video_id) FROM catalog.videos)
            """)
            print(f"Catalog commit {monotonic()-start:.3f}s")
            try:
                writer.execute("DELETE FROM text.subtitle_sentence_units WHERE video_id='video-1'")
            except duckdb.TransactionException as error:
                if "conflict" not in str(error).lower():
                    raise
                print("Same-row edit rejected:", type(error).__name__)
            else:
                raise AssertionError("Conflicting delete succeeded")
