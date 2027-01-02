"""Single-owner claims. Expired or interrupted requests require explicit reconciliation."""
import datetime as dt
from pathlib import Path
import re
import subprocess
import tempfile
import time
from zoneinfo import ZoneInfo

import duckdb

from py_scripts.lib.talent_lifecycle import policy
from . import publication as pub
from .control import token
from .readiness import recovered
from .protocol import LIMIT, adapter, digest, read, require, write


def blocked(root):
    if (root / "Logs/collection-active").exists():
        return True
    for options, names in [
        ([], ["talent_analytics_nightly", "sda-collect-catalog", "sda-collect-files",
              "sda-publish-files", "sda-publish-viewers", "sda-publish-dashboard"]),
        (["--user"], ["sun-data-subtitle-backfill", "sda-subtitle-recovery-20261231"]),
    ]:
        states = subprocess.check_output(
            ["systemctl", *options, "show", "-p", "ActiveState", "--value", *names],
            timeout=5, text=True).split()
        if len(states) != len(names) or not set(states) <= {"inactive", "failed"}:
            return True
    return False


def allowed(m):
    require(policy.records())
    return policy.allowed(m["talent_code"], m["channel_id"], activity="processing")


def prepare(database, folder, req, video=None):
    adapter("snapshot", folder, *([video] if video else []))
    if not (folder / "track.json").exists():
        return None
    m = read(folder / "track.json")
    require(allowed(m) and m["scope"] == "full_track" and m["pipeline"] == "subtitle_sentence_v2")
    snap = folder / "snapshot.duckdb"
    require(0 < snap.stat().st_size <= LIMIT and not Path(str(snap) + ".wal").exists())
    with duckdb.connect(str(database), read_only=True) as live:
        base = pub.baseline(live, m)
    with duckdb.connect(str(snap), read_only=True) as copy:
        check = pub.baseline(copy, m)
        require(all(base[i] == check[i] for i in (0, 1, 3)))
        require(copy.execute("SELECT count(*) FROM text.subtitle_units").fetchone()[0] == m["rows"])
        require(copy.execute("SELECT video_id,channel_id,talent_code FROM catalog.videos").fetchall()
                == [(m["video_id"], m["channel_id"], m["talent_code"])])
    write(folder / "baseline.json", base)
    write(folder / "issued.json", check)
    manifest = dict(m, id=req, v=1, state="ready", bytes=snap.stat().st_size, db_sha256=digest(snap))
    write(folder / "manifest", manifest)
    return manifest


class Claims:
    def __init__(self, root, database, state):
        self.root, self.database, self.state = root, database, state
        self.owner = state / "owner"
        self.control = root / "Logs/subtitle_sentence_backfill/control"

    def claim(self, job):
        owner = token(self.owner)
        if not owner:
            unfinished = [p.name for p in self.state.glob("*/manifest")
                          if not (p.parent / "receipt").exists() and p.parent != job]
            if unfinished:
                return "busy"
        if owner and owner != job.name:
            return "busy"
        if job.exists():
            if (job / "receipt").exists():
                return "empty"
            require((job / "manifest").is_file())
            if not owner:
                write(self.owner, job.name)
            return read(job / "manifest")
        if blocked(self.root) or not pub.available() or token(self.control / "active"):
            return "busy"
        if not recovered(self):
            return "busy"
        if dt.datetime.now(ZoneInfo("America/New_York")).hour >= 14:
            return "paused"
        with tempfile.TemporaryDirectory(dir=self.state) as tmp:
            folder = Path(tmp) / "track"
            folder.mkdir()
            manifest = prepare(self.database, folder, job.name)
            if not manifest:
                return "empty"
            if blocked(self.root):
                return "busy"
            folder.rename(job)
            write(self.owner, job.name)
        return manifest

    def decision(self, job, m):
        if (job / "stop").exists():
            return token(job / "stop")
        active = token(job / "token")
        if active and token(self.control / "stop.request") == active:
            return "cancel"
        if not allowed(m):
            return "paused"
        return "run"

    def status(self, job, msg):
        require(set(msg) == {"active", "stages"})
        active, stages = msg["active"], msg["stages"]
        m = read(job / "manifest")
        require(type(stages) is list and len(stages) <= 2)
        if active is not None:
            require(type(active) is str and re.fullmatch("[a-f0-9-]{36}", active))
            prior = token(job / "token")
            require(token(self.control / "active") in (None, prior))
            if prior and prior != active:
                state = self.decision(job, m)
                if state != "run":
                    write(job / "stop", state)
                    return state
            write(job / "token", active)
            write(self.control / "active", active, 0o644)
            for item in stages:
                require(item["token"] == active and item["video_id"] == m["video_id"])
                require(set(item) <= {"token", "run_id", "video_id", "title", "language",
                                      "track_type", "stage", "done", "total"})
                slot = "fullstop" if item["stage"] in ("loading_fullstop", "punctuating", "awaiting_speakers") else "main"
                write(self.control / f"stage-{slot}.json", item, 0o644)
        else:
            require(not stages)
        state = self.decision(job, m)
        if state == "run":
            with duckdb.connect(str(self.database), read_only=True) as con:
                if pub.fingerprint(con, m) != read(job / "baseline.json")[0]:
                    state = "stale"
        if state != "run":
            write(job / "stop", state)
        write(job / "heartbeat", str(int(time.time())))
        return state

    def finish(self, job):
        if token(self.owner) != job.name:
            return
        active = token(job / "token")
        if active:
            if token(self.control / "active") == active:
                code = 0 if read(job / "receipt")["state"] == "committed" else 1
                write(self.control / "last.result", f"{active}\nexit_status={code}", 0o644)
            for name in ("stop.request", "active"):
                path = self.control / name
                if token(path) == active:
                    path.unlink()
            for stage in self.control.glob("stage-*.json"):
                if read(stage).get("token") == active:
                    stage.unlink()
        self.owner.unlink()
        (job / "snapshot.duckdb").unlink(missing_ok=True)
