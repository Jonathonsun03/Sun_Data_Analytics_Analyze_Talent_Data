"""One-time recovery barrier, populated locally by the CT104 operator."""
import datetime as dt
from pathlib import Path
import subprocess

import duckdb

from .protocol import read, write


def recovered(claims):
    gate = claims.state / "recovery.json"
    if not gate.exists():
        return False
    target = read(gate)
    if target.get("verified_at"):
        return True
    result = claims.control / "last.result"
    if not result.exists() or result.read_text().splitlines() != [target["token"], "exit_status=0"]:
        return False
    batch = Path("/run/user/1000/sda-inbound") / target["date"]
    if not (batch / "received").exists():
        return False
    if read(batch / "files.json") != read(batch / "scope.json"):
        # Worker ordering is immaterial, but partial recovery needs operator review.
        if sorted_rows(batch / "files.json") != sorted_rows(batch / "scope.json"):
            return False
    with duckdb.connect(str(claims.database), read_only=True) as con:
        row = con.execute("""SELECT status FROM ops.pipeline_runs
            WHERE pipeline_run_id=? AND pipeline_name='subtitle_sentence_backfill'
            AND completed_at IS NOT NULL""", [target["run"]]).fetchone()
        if row != ("completed",):
            return False
    sql = """SELECT count(DISTINCT pipeline_name) FROM ops.pipeline_runs
         WHERE status='completed' AND started_at >= :'start'::timestamp
         AND started_at < :'start'::timestamp + interval '10 hours'
         AND pipeline_name IN ('datalake_reconciliation','viewer_activity_refresh')"""
    count = subprocess.check_output(
        ["/usr/bin/psql", "-XqAtw", "-h", "/var/run/postgresql", "-U", "sda_reader",
         "-d", "talent_lakehouse", "-v", "ON_ERROR_STOP=1", "-v", "start=" + target["start"]],
        input=sql + ";\n", timeout=8, text=True, stderr=subprocess.DEVNULL)
    if count.strip() != "2":
        return False
    target["verified_at"] = dt.datetime.now(dt.timezone.utc).isoformat()
    write(gate, target)
    return True


def sorted_rows(path):
    return sorted((r["channel_id"], r["channel_name"]) for r in read(path))
