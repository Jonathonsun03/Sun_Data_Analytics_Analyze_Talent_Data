"""Crash and offline capture checks for the disposable JohnnySuncakes owner."""

import multiprocessing
import os
from threading import Timer
from time import monotonic
from unittest.mock import patch

from py_scripts.lib.lakehouse_connection import connect_lakehouse
from py_scripts.lib.quack_checks import run_client
from py_scripts.lib.quack_pilot import demo_service
from py_scripts.lib.talent_backup import capture


def _serve(extension, port, db, pipe):
    with demo_service(extension, port, db) as (_, settings, _):
        pipe.send(settings)
        pipe.poll(90)


def _interrupt(process, db):
    import duckdb

    with connect_lakehouse(db, read_only=False) as writer:
        writer.execute("BEGIN")
        writer.execute("UPDATE text.subtitle_sentence_units SET sentence_text = sentence_text || '?'")
        writer.execute("INSERT INTO main.pilot_tx VALUES (5)")
        # Race the commit. Either durable outcome is legal, a mixed result is not.
        timer = Timer(0.001, process.kill)
        timer.start()
        try:
            writer.execute("COMMIT")
            print("Commit acknowledged before owner loss")
        except duckdb.Error as error:
            print("Commit outcome unknown:", type(error).__name__)
        finally:
            timer.join()
            process.join(10)
    if process.is_alive():
        raise RuntimeError("Owner still running")
    try:
        with connect_lakehouse(db):
            raise AssertionError("Service loss allowed a direct open")
    except RuntimeError as error:
        if "Could not attach" not in str(error):
            raise
        print("Service unavailable, attach failed closed")


def _crash_owner(extension, port, db):
    ctx = multiprocessing.get_context("spawn")
    parent, child = ctx.Pipe()
    process = ctx.Process(target=_serve, args=(extension, port, db, child))
    with parent, child:
        process.start()
        try:
            if not parent.poll(45):
                raise TimeoutError("Disposable owner did not start")
            settings = parent.recv()
            with patch.dict(os.environ, settings, SDA_QUACK_PILOT_DB=str(db)):
                _interrupt(process, db)
                run_client(settings, "test_quack_dashboard", str(db), "--offline")
        finally:
            if process.is_alive():
                process.kill()
            process.join()
            process.close()


def _state(con):
    rows = con.execute("""
        SELECT sentence_unit_key, sentence_text, source_subtitle_unit_keys
        FROM text.subtitle_sentence_units ORDER BY sentence_number
    """).fetchall()
    return rows, con.execute("SELECT i FROM main.pilot_tx ORDER BY i").fetchall()


def _reconcile(con, old, new):
    current = _state(con)
    if current == new:
        print("Commit present, skipping replay")
        return
    if current != old:
        raise AssertionError("Partial or divergent publication")
    print("Prior state intact, retrying once")
    con.execute("BEGIN")
    con.execute("UPDATE text.subtitle_sentence_units SET sentence_text = sentence_text || '?'")
    con.execute("INSERT INTO main.pilot_tx VALUES (5)")
    con.execute("COMMIT")


def verify_recovery(extension, port, db):
    if db.name != "pilot.duckdb" or os.environ.get("SDA_QUACK_PILOT_DB"):
        raise ValueError("Expected an isolated fixture and no inherited pilot settings")
    with connect_lakehouse(db) as reader:
        old = _state(reader)
    new = ([(key, text + "?", keys) for key, text, keys in old[0]], old[1] + [(5,)])
    _crash_owner(extension, port, db)
    start = monotonic()
    with connect_lakehouse(db, read_only=False) as owner:
        _reconcile(owner, old, new)
        _reconcile(owner, old, new)
        # The demo lacks three sources used by the primary backup evidence query.
        owner.execute("CREATE SCHEMA qualitative")
        owner.execute("CREATE TABLE qualitative.coding(created_at TIMESTAMP)")
        owner.execute("CREATE TABLE text.chat_messages(i INTEGER)")
        owner.execute("CREATE TABLE text.subtitle_units(i INTEGER)")
        owner.execute("CHECKPOINT")
    print(f"Offline recovery {monotonic()-start:.3f}s")
    target = db.with_name("captured.duckdb")
    start = monotonic()
    capture(db, target, primary=True)
    with connect_lakehouse(target) as restored:
        if _state(restored) != new:
            raise AssertionError("Recovered sentences or commit marker changed")
    print(f"Offline capture and read-back {monotonic()-start:.3f}s")
