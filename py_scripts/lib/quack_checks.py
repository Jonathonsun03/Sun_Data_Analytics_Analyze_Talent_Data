"""Cross-process assertions for the disposable Quack service."""

import os
import subprocess

from py_scripts.lib.quack_pilot import pilot_reader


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
    owner.execute("CREATE TABLE main.pilot_tx (i INTEGER PRIMARY KEY)")
    owner.execute("BEGIN")
    try:
        owner.execute("INSERT INTO main.pilot_tx VALUES (1)")
        run_client(dict(settings, SDA_QUACK_PILOT_DB=str(db)), "test_quack_dashboard", str(db))
    except BaseException:
        owner.execute("ROLLBACK")
        raise
    owner.execute("COMMIT")
    run_client(settings, "test_subtitle_sentence_publish", "--quack-pilot")
    with pilot_reader(settings) as reader:
        values = reader.execute("SELECT i FROM main.pilot_tx ORDER BY i").fetchall()
        if reader.execute("SELECT count(*) FROM catalog.videos").fetchone() != (180,):
            raise AssertionError("Python client could not read the synthetic catalog")
    if values != [(1,), (3,)] or owner.execute("FROM main.pilot_tx ORDER BY i").fetchall() != values:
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
