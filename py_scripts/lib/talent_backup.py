"""Daily and manual encrypted backup. Never open a production database for writing."""

from contextlib import nullcontext
import fcntl
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import time

from py_scripts.lib import backup_status
from py_scripts.lib.backup_evidence import evidence
from py_scripts.lib.lakehouse_connection import connect_lakehouse
from py_scripts.lib.postgres_backup import check_postgres, full_snapshot_postgres
from py_scripts.lib.utils.paths import REPO_ROOT, default_talent_root, unified_database_path

MOUNT = Path("/mnt/staging")
STATE = Path.home() / ".local/state/sun-talent-backup"
RESTIC = REPO_ROOT / ".venv/bin/restic"


def require_destination(mount):
    result = subprocess.run(
        ["findmnt", "-rn", "-M", str(mount), "-o", "SOURCE,FSTYPE,VFS-OPTIONS"],
        capture_output=True, text=True,
    )
    fields = result.stdout.split()
    if (result.returncode or len(fields) != 3
            or fields[:2] != ["//192.168.1.128/Staging", "cifs"]
            or "rw" not in fields[2].split(",")):
        raise RuntimeError("Missing, wrong or read-only staging mount")
    folder = mount / "backup"
    if folder.resolve(strict=True) != folder or folder.stat().st_dev != mount.stat().st_dev:
        raise RuntimeError("Unexpected backup directory")
    return folder


def require_idle(*, before_lakehouse=False):
    for scope, units in [
        ([], ["talent_analytics_nightly"]),
        (["--user"], ["sun-data-subtitle-backfill", "sun-data-title-classification-check",
                      "sun-data-title-classification-weekly"]),
    ]:
        if before_lakehouse:
            timers = [f"{unit}.timer" for unit in units]
            upcoming = json.loads(subprocess.check_output(
                ["systemctl", *scope, "list-timers", "--all", "--output=json", *timers],
                text=True,
            ))
            # The reader lock excludes writers until the bounded copy finishes.
            for timer in upcoming:
                deadline = timer.get("next") or 0
                if deadline and deadline / 1_000_000 <= time.time() + 300:
                    raise RuntimeError(f"Deferred: {timer['unit']} due within five minutes")
        for unit in units:
            status = subprocess.check_output(
                ["systemctl", *scope, "show", "-p", "ActiveState", "--value", unit],
                text=True,
            ).strip()
            if status == "failed":
                details = subprocess.check_output(
                    ["systemctl", *scope, "show", "-p",
                     "ActiveState,MainPID,ControlPID,TasksCurrent", unit], text=True,
                )
                state = dict(line.split("=", 1) for line in details.splitlines())
                if (state.get("ActiveState") == "failed"
                        and state.get("MainPID") == state.get("ControlPID") == "0"
                        and state.get("TasksCurrent") in {"0", "[not set]"}):
                    print(f"Warning: {unit} failed and stopped. Check its journal.", flush=True)
                    continue
            if status != "inactive":
                raise RuntimeError(f"Deferred: {unit} is {status}. Retry in a quiet window.")


def capture(db, target, *, primary=False):
    wal = Path(str(db) + ".wal")
    before = db.stat()
    if wal.exists():
        raise RuntimeError(f"Deferred: WAL present for {db.name}")
    target.parent.mkdir(parents=True, exist_ok=True)
    print(f"Capturing {db.name} ({before.st_size / 2**20:.1f} MiB)", flush=True)
    # A separate copy process cannot release the parent's POSIX DuckDB lock.
    with connect_lakehouse(db, read_only=True) as connection:
        if primary:
            expected = evidence(connection)
        if wal.exists():
            raise RuntimeError("Deferred: WAL appeared")
        subprocess.run(
            ["dd", f"if={db}", f"of={target}", "bs=4M", "status=none"],
            check=True, timeout=180 if primary else 600,
        )
        after = db.stat()
        if (wal.exists() or before.st_ino != after.st_ino
                or before.st_mtime_ns != after.st_mtime_ns
                or target.stat().st_size != before.st_size):
            raise RuntimeError("Database changed during capture")
    with connect_lakehouse(target, read_only=True) as copy:
        if primary:
            if expected != evidence(copy):
                raise RuntimeError("Lakehouse validation failed")
            target.with_suffix(".evidence.json").write_text(json.dumps(expected))
        copy.execute("SELECT count(*) FROM duckdb_tables()").fetchone()


def restic(*args, output=False):
    return subprocess.run(
        [RESTIC, "-r", "./talent-restic", "--password-file", STATE / "password", *args],
        check=True, text=True, stdout=subprocess.PIPE if output else None,
        env={**os.environ, "GODEBUG": "asyncpreemptoff=1"},
    ).stdout


def repository():
    repo = Path("talent-restic")
    password = STATE / "password"
    identity = STATE / "repository-id"
    if repo.is_symlink():
        raise RuntimeError("Repository symlink refused")
    if not repo.is_dir() or not password.is_file() or not identity.is_file():
        raise RuntimeError("Missing initialized repository or recovery credentials")
    if identity.read_text() != restic("cat", "config", output=True):
        raise RuntimeError("Unexpected Restic repository")


def run(*, lakehouse_only=False, postgres_check=False):
    os.umask(0o077)
    folder = require_destination(MOUNT)
    root = default_talent_root().resolve(strict=True)
    db = unified_database_path().resolve(strict=True)
    if db != root / "Data_lakehouse/talent_lakehouse.duckdb":
        raise RuntimeError("Unexpected lakehouse path")
    sources = [root, *(root.parent / name for name in ("Processed", "Company_data", "Reports"))]
    for project in (REPO_ROOT, REPO_ROOT.parent / "Sun_Data_Analytics_Talent_Repo"):
        sources.extend([project / ".env", project / "config"])
    if lakehouse_only:
        sources = []
    if any(not p.exists() for p in sources) or root.stat().st_dev == folder.stat().st_dev:
        raise RuntimeError("Incomplete sources or shared destination")
    require_idle()
    STATE.mkdir(mode=0o700, parents=True, exist_ok=True)
    with (
        (STATE / "lock").open("a") as lock,
        tempfile.TemporaryDirectory(dir=STATE) as tmp,
        tempfile.TemporaryDirectory(prefix="talent-db-", dir="/tmp") as primary_tmp,
    ):
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        os.chdir(folder)
        if not Path.cwd().samefile(require_destination(MOUNT)):
            raise RuntimeError("Destination changed")
        if shutil.disk_usage(".").free < 35 * 2**30 or shutil.disk_usage(tmp).free < 12 * 2**30:
            raise RuntimeError("Insufficient free space")
        if postgres_check:
            repository()
            check_postgres(root.parent / "Processed", restic)
            return
        if shutil.disk_usage(primary_tmp).free < db.stat().st_size + 2**30:
            raise RuntimeError("Insufficient temporary space for the lakehouse")
        if not lakehouse_only:
            backup_status.begin()
        repository()
        databases = {db} if lakehouse_only else {p for src in sources for p in src.rglob("*.duckdb")}
        if db not in databases:
            raise RuntimeError("Missing lakehouse")
        for path in sorted(databases):
            require_idle(before_lakehouse=path == db)
            base = Path(primary_tmp if path == db else tmp)
            capture(path, base / path.relative_to(root.parent), primary=path == db)
        require_idle()
        manifest = (Path(primary_tmp) / db.relative_to(root.parent)).with_suffix(".evidence.json")
        postgres = nullcontext() if lakehouse_only else full_snapshot_postgres(
            root.parent / "Processed", manifest,
        )
        with postgres:
            require_idle()
            _upload(sources, tmp, primary_tmp, lakehouse_only)
        print("Checking repository metadata...", flush=True)
        restic("check")
        if not lakehouse_only:
            backup_status.finish(restic, enabled=(STATE / "verified-full").is_file())
            (STATE / "SUCCESS").touch()
        print("Backup complete. Isolated restore validation still pending.")


def _upload(sources, tmp, primary_tmp, lakehouse_only):
    print("Uploading encrypted snapshot. Keep this terminal open.", flush=True)
    exclusions = [f"--exclude={src}/**/*.duckdb" for src in sources]
    tag = "lakehouse" if lakehouse_only else "talent"
    restic("backup", "--group-by", "host,tags", "--tag", tag, *exclusions,
           "--exclude=*.duckdb.wal*",
           "--exclude=*.duckdb.tmp", "--exclude=.write.lock",
           "--exclude=authorization_urls.log", "--exclude=talent-backup.json", *sources, tmp, primary_tmp)
