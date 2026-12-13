"""Cross-process assertions for the disposable Quack service."""

import os
import subprocess

import sys
from time import monotonic

from py_scripts.lib.lakehouse_connection import connect_lakehouse


def run_client(settings, script, *args):
    result = subprocess.run(
        ["Rscript", "--vanilla", f"r_scripts/tests/{script}.R", *args],
        env={**os.environ, **settings, "TZ": "UTC"},
        text=True, capture_output=True, timeout=120,
    )
    output = (result.stdout + result.stderr).replace(settings["QTOKEN"], "[redacted]")
    if result.returncode:
        raise RuntimeError(output)
    print(output.strip())


def verify_service(owner, settings, db):
    settings = dict(settings, SDA_QUACK_PILOT_DB=str(db), PILOT_PYTHON=sys.executable)
    owner.execute("CREATE TABLE main.pilot_tx (i INTEGER PRIMARY KEY)")
    owner.execute("BEGIN")
    try:
        owner.execute("INSERT INTO main.pilot_tx VALUES (1)")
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
    if result != (2, 1, 2):
        raise AssertionError(f"Unexpected sentence, checkpoint and completed run counts: {result}")
    owner.execute("BEGIN")
    try:
        owner.execute("DELETE FROM text.subtitle_sentence_units WHERE video_id = 'video-1'")
    finally:
        owner.execute("ROLLBACK")
    print("Owner confirmed rollback, concurrent commits and idempotent subtitle publication.")


if __name__ == "__main__":
    # Invoked by the R writer before it rolls back the uncommitted delete.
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
