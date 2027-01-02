"""Forced-command endpoint. A lost worker retains its claim until reconciliation."""
from contextlib import contextmanager
import fcntl
import json
import os
from pathlib import Path
import shutil
import sys
import tempfile

from py_scripts.lib.utils.paths import default_talent_root, processed_root, unified_database_path
from . import publication as pub
from .claims import Claims, blocked
from .control import ensure_lock, token
from .protocol import COMMAND, digest, line, packet, read, require, write
from .validate import validate


@contextmanager
def exclusive(path):
    with path.open("a") as handle:
        fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
        yield


def _accept(claims, job, work, sha, code):
    pending = job / "pending"
    if pending.exists():
        info = read(pending)
        require(info["sha256"] == sha)
        if info.get("result"):
            return info
    require(not blocked(claims.root))
    manifest = read(job / "manifest")
    require(digest(job / "snapshot.duckdb") == manifest["db_sha256"])
    meta = read(job / "track.json")
    change = validate(work, job, code)
    info = {"sha256": sha, "change": change}
    write(pending, info)
    if change:
        require(not blocked(claims.root))
        if change["pub"]:
            require(pub.available())
        result = pub.commit(
            claims.database, job, work, change,
            lambda: claims.decision(job, meta) == "run" and not blocked(claims.root)
        )
    else:
        result = "superseded" if code == 125 or claims.decision(job, meta) != "run" else "checkpointed"
    info["result"] = result
    write(pending, info)
    return info


def submit(claims, job, stream):
    manifest = read(job / "manifest")
    with tempfile.TemporaryDirectory(dir=job) as tmp:
        work = Path(tmp)
        sha, code = packet(stream, work, manifest)
        receipt = job / "receipt"
        if receipt.exists():
            reply = read(receipt)
            require(reply["sha256"] == sha)
            claims.finish(job)
            return reply
        require(token(claims.owner) == job.name)
        info = _accept(claims, job, work, sha, code)
        if info["result"] == "committed":
            pub.reconcile(claims.database, manifest, info["change"])
        reply = dict(v=1, id=job.name, state=info["result"], sha256=sha)
        write(receipt, reply)
        claims.finish(job)
        return reply


def dispatch(claims, action, job, stream, output):
    if action == "claim":
        return claims.claim(job)
    if action == "submit":
        return submit(claims, job, stream)
    require(token(claims.owner) == job.name and not (job / "receipt").exists())
    if action == "snapshot":
        path = job / "snapshot.duckdb"
        require(digest(path) == read(job / "manifest")["db_sha256"])
        # Always return the identical snapshot on retry. Status gates new inference.
        with path.open("rb") as data:
            shutil.copyfileobj(data, output)
        return None
    _, msg = line(stream)
    require(not stream.read(1))
    if msg.get("active"):
        ensure_lock(job, claims.control)
    return claims.status(job, msg)


def main():
    os.umask(0o077)
    match = COMMAND.fullmatch(os.environ.get("SSH_ORIGINAL_COMMAND", ""))
    require(match is not None)
    action, req = match.groups()
    os.environ["XDG_RUNTIME_DIR"] = f"/run/user/{os.getuid()}"
    root = default_talent_root()
    state = processed_root(root) / "subtitle-v1"
    state.mkdir(mode=0o700, parents=True, exist_ok=True)
    require(not state.is_symlink() and state.stat().st_uid == os.getuid()
            and not state.stat().st_mode & 0o077)
    claims = Claims(root, unified_database_path(), state)
    try:
        with exclusive(state / "exchange.lock"), exclusive(claims.control.parent / "backfill.lock"):
            result = dispatch(claims, action, state / req, sys.stdin.buffer, sys.stdout.buffer)
    except BlockingIOError:
        if action != "claim":
            raise
        result = "busy"
    if result is not None:
        reply = result if isinstance(result, dict) else dict(id=req, state=result, v=1)
        print(json.dumps(reply, separators=(",", ":")))
