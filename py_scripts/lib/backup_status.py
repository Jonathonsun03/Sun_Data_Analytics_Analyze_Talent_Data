"""Publish only non-secret backup metadata for the internal admin dashboard."""

import json
import os
from pathlib import Path
import subprocess
import tempfile
import time

from py_scripts.lib.utils.paths import default_talent_root

KEEP = {"daily": 7, "weekly": 4, "monthly": 3}


def timer_info():
    """Report the actual timer state observed at publication, in epoch seconds."""
    fields = {}
    for name in ("NextElapseUSecRealtime", "LastTriggerUSec"):
        value = subprocess.check_output(
            ["systemctl", "--user", "show", "sun-data-backup.timer", "-p", name, "--value"],
            text=True, env={**os.environ, "LC_ALL": "C"},
        ).strip()
        fields[name] = int(subprocess.check_output(["date", "-d", value, "+%s"])) if value else 0
    # While the oneshot runs, systemd can leave NextElapse unset until exit.
    next_run, trigger = fields.values()
    if trigger and next_run <= trigger and 0 <= time.time() - trigger < 90:
        next_run = (trigger // 86400 + 1) * 86400 + 1800
    return next_run, trigger


def publish(**changes):
    directory = default_talent_root().parent / "Processed" / "Logs"
    path = directory / "talent-backup.json"
    if path.is_symlink():
        raise RuntimeError("Refusing linked backup status")
    data = json.loads(path.read_text()) if path.exists() else {}
    data.update(changes, updated=int(time.time()), keep=KEEP)
    with tempfile.NamedTemporaryFile(dir=directory, mode="w", delete=False) as stream:
        json.dump(data, stream)
    pending = Path(stream.name)
    pending.chmod(0o644)
    pending.replace(path)


def begin(result="Running"):
    next_run, trigger = timer_info()
    scheduled = 0 <= time.time() - trigger < 90
    publish(result=result, mode="Scheduled" if scheduled else "Manual", next_run=next_run)


def finish(restic, *, enabled):
    """Only called after a successful full backup and repository check."""
    snapshots = json.loads(restic("snapshots", "--tag", "talent", "--json", output=True))
    latest = max(snapshots, key=lambda snapshot: snapshot["time"])
    publish(snapshot=latest["short_id"], success=int(time.time()), result="Checked",
            retention="Pending" if enabled else "Preview")
    options = [arg for key, count in KEEP.items() for arg in (f"--keep-{key}", str(count))]
    restic("forget", "--tag", "talent", "--group-by", "host,tags", *options,
           "--prune" if enabled else "--dry-run")
    if enabled:
        restic("check")
        publish(retention="Enabled")
