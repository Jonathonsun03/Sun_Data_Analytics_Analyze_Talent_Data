"""Publish sanitized service states for the read-only administration dashboard."""

from datetime import datetime, timezone
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time

from py_scripts.lib.utils.paths import default_talent_root


UNITS = {
    "nightly": "talent_analytics_nightly",
    "catalog": "sda-collect-catalog",
    "metadata": "sda-publish-catalog",
    "collection": "sda-collect-files",
    "postgres": "sda-publish-files",
    "viewers": "sda-publish-viewers",
    "dashboard": "sda-publish-dashboard",
    "handoff": "sda-subtitle-handoff",
}
TIMER = "talent_analytics_nightly.timer"


def _epoch(value):
    if not value or value == "n/a":
        return None
    stamp = datetime.strptime(value, "%a %Y-%m-%d %H:%M:%S UTC")
    return int(stamp.replace(tzinfo=timezone.utc).timestamp())


def read_services() -> dict:
    """Only query allowlisted systemd properties. Never read environment or logs."""
    props = ("Id,ActiveState,Result,InactiveExitTimestamp,InactiveEnterTimestamp,"
             "NextElapseUSecRealtime,ConditionResult,ExecMainPID")
    result = subprocess.run(
        ["systemctl", "show", "-p", props, TIMER, *(v + ".service" for v in UNITS.values())],
        env={**os.environ, "LC_ALL": "C", "TZ": "UTC"}, timeout=10, check=True,
        text=True, capture_output=True,
    )
    units = {}
    for block in result.stdout.strip().split("\n\n"):
        fields = dict(line.split("=", 1) for line in block.splitlines() if "=" in line)
        units[fields["Id"]] = fields
    return units


def _state(unit):
    start = _epoch(unit.get("InactiveExitTimestamp"))
    end = _epoch(unit.get("InactiveEnterTimestamp"))
    active = unit["ActiveState"]
    if active == "failed":
        status = "Failed"
    elif active in {"active", "activating", "deactivating"}:
        status = "Running"
    elif not start or not end or end < start:
        status = "Unknown"
    elif unit.get("Result") == "exec-condition" or unit.get("ConditionResult") == "no":
        status = "Skipped"
    elif unit.get("Result") == "success":
        status = "Completed"
    else:
        status = "Failed"
    return {"state": status, "start": start, "end": end if status != "Running" else None}


def snapshot(units: dict, previous: dict, now: int) -> dict:
    """Limit stages to the same invocation. Short oneshots can unload between polls."""
    timer = units[TIMER]
    stages = {key: _state(units[name + ".service"]) for key, name in UNITS.items()}
    main = stages["nightly"]
    start = main["start"]
    if not start and main["state"] == "Unknown":
        main = previous.get("stages", {}).get("nightly", main)
        start = main["start"]
        stages["nightly"] = main
    prior = previous.get("stages", {})
    for key, stage in list(stages.items()):
        if key == "nightly":
            continue
        if not start or not stage["start"] or stage["start"] < start:
            stages[key] = {"state": "Unknown"}
            old = prior.get(key, {})
            if start and start == prior.get("nightly", {}).get("start") and old.get(
                "state"
            ) in {"Completed", "Failed", "Skipped"}:
                stages[key] = old
        if key != "handoff" and main["state"] == "Completed":
            # The parent awaits each command and fails on any dependency error.
            if stages[key]["state"] != "Completed" or (
                main["end"] and (stages[key].get("start") or 0) > main["end"]
            ):
                stages[key] = {"state": "Completed"}
    return {
        "version": 1, "updated": now, "stages": stages,
        "timer": timer["ActiveState"], "next": _epoch(timer.get("NextElapseUSecRealtime")),
    }


def publish() -> None:
    """Replace the host snapshot atomically, independent of all production jobs."""
    path = default_talent_root().parent / "Processed" / "Logs" / "talent-host.json"
    if path.is_symlink() or not path.parent.is_dir():
        raise RuntimeError("Expected the existing processed log directory")
    try:
        previous = json.loads(path.read_text())
    except (FileNotFoundError, json.JSONDecodeError):
        previous = {}
    data = snapshot(read_services(), previous, int(time.time()))
    with tempfile.NamedTemporaryFile(dir=path.parent, delete=False, mode="w") as stream:
        pending = Path(stream.name)
        json.dump(data, stream)
    pending.chmod(0o640)
    pending.replace(path)
