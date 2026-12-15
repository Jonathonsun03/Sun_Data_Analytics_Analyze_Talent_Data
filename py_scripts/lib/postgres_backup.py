"""Logical PostgreSQL capture and isolated verification for talent Restic backups."""

from contextlib import contextmanager
import json
from pathlib import Path
import shutil
import subprocess
import tempfile

BIN = Path("/usr/lib/postgresql/17/bin")
SOURCE = ["-h", "/var/run/postgresql", "-p", "5432", "-U", "sda_reader", "-d", "talent_lakehouse"]
ARCHIVE = "talent_lakehouse.dump"
COUNTS = "postgres-counts.json"
# Only application tables. Let PostgreSQL quote every identifier.
COUNT_SQL = r"""
SELECT format('SELECT %L, count(*) FROM %I.%I', schemaname || '.' || tablename,
              schemaname, tablename)
FROM pg_tables
WHERE schemaname NOT IN ('pg_catalog', 'information_schema')
  AND schemaname !~ '^pg_'
ORDER BY schemaname, tablename
\gexec
"""


def _psql(connection):
    return [BIN / "psql", "-X", "-w", "-qAt", "-v", "ON_ERROR_STOP=1", *connection]


def _counts(output):
    counts = {}
    for row in output.splitlines():
        name, count = row.rsplit("|", 1)
        counts[name] = int(count)
    if not {"catalog.videos", "ops.source_files", "text.chat_messages",
            "text.subtitle_units", "clean.video_geography"} <= counts.keys():
        raise RuntimeError("Missing PostgreSQL migration tables")
    return counts


def capture_postgres(directory):
    """Keep the exporting transaction open until pg_dump has read its snapshot."""
    print("Capturing PostgreSQL with reader access", flush=True)
    archive = directory / ARCHIVE
    with subprocess.Popen(_psql(SOURCE), text=True, stdin=subprocess.PIPE,
                          stdout=subprocess.PIPE) as session:
        try:
            session.stdin.write("BEGIN ISOLATION LEVEL REPEATABLE READ READ ONLY;\n"
                                "SELECT pg_export_snapshot();\n")
            session.stdin.flush()
            snapshot = session.stdout.readline().strip()
            if not snapshot:
                raise RuntimeError("Failed to export PostgreSQL snapshot")
            subprocess.run([BIN / "pg_dump", "-w", *SOURCE, "-Fc", "-Z1",
                            "--snapshot", snapshot, "-f", archive], check=True)
            output, _ = session.communicate(COUNT_SQL + "COMMIT;\n")
            if session.returncode:
                raise RuntimeError("PostgreSQL count capture failed")
        finally:
            if session.poll() is None:
                session.terminate()
    counts = _counts(output)
    (directory / COUNTS).write_text(json.dumps(counts, sort_keys=True))
    print(f"Captured {len(counts)} PostgreSQL tables", flush=True)
    return counts


@contextmanager
def _private_server(directory):
    """Use only a private Unix socket and an empty data directory on the HDD."""
    data = directory / "cluster"
    with tempfile.TemporaryDirectory(dir="/tmp", prefix="pg-verify-") as socket:
        subprocess.run([BIN / "initdb", "-D", data, "--auth-local=peer",
                        "--auth-host=reject", "--encoding=UTF8", "--no-sync"],
                       check=True, stdout=subprocess.DEVNULL)
        ctl = [BIN / "pg_ctl", "-D", data, "-w"]
        subprocess.run([*ctl, "-l", directory / "restore.log", "-o",
                        f"-k {socket} -p 55432 -c listen_addresses=''", "start"], check=True)
        try:
            yield ["-h", socket, "-p", "55432", "-d", "postgres"]
        finally:
            subprocess.run([*ctl, "-m", "fast", "stop"], check=True)


def verify_postgres(directory):
    """Restore a trusted archive into a disposable server. Never connect to live data."""
    expected = json.loads((directory / COUNTS).read_text())
    with tempfile.TemporaryDirectory(dir=directory.parent, prefix="pg-restore-") as tmp:
        with _private_server(Path(tmp)) as connection:
            subprocess.run([BIN / "pg_restore", "-w", *connection, "--exit-on-error",
                            "--no-owner", "--no-privileges", directory / ARCHIVE], check=True)
            result = subprocess.check_output(_psql(connection), input=COUNT_SQL, text=True)
    if _counts(result) != expected:
        raise RuntimeError("Restored table counts differ from the PostgreSQL snapshot")
    print(f"Verified PostgreSQL restore across {len(expected)} tables", flush=True)


@contextmanager
def full_snapshot_postgres(processed, manifest):
    """Hold the private capture inside the existing Processed source until upload."""
    if shutil.disk_usage(processed).free < 15 * 2**30:
        raise RuntimeError("Insufficient PostgreSQL backup workspace")
    with tempfile.TemporaryDirectory(dir=processed, prefix="pg-backup-") as tmp:
        directory = Path(tmp)
        capture_postgres(directory)
        evidence = json.loads(manifest.read_text())
        evidence["postgres_directory"] = directory.name
        manifest.write_text(json.dumps(evidence))
        yield


def verify_full_postgres(processed, evidence):
    """Require the recorded archive for new full backups. Accept legacy snapshots."""
    if "postgres_directory" not in evidence:
        print("Legacy snapshot without PostgreSQL coverage", flush=True)
        return
    name = evidence.pop("postgres_directory")
    if not isinstance(name, str) or not name.startswith("pg-backup-") or Path(name).name != name:
        raise RuntimeError("Invalid PostgreSQL backup directory")
    directory = processed / name
    if any(path.resolve() != path or not path.is_file()
           for path in (directory / ARCHIVE, directory / COUNTS)):
        raise RuntimeError("Missing or linked PostgreSQL backup files")
    verify_postgres(directory)


def check_postgres(processed, restic):
    """Read back the exact new encrypted snapshot without invoking full retention."""
    if shutil.disk_usage(processed).free < 40 * 2**30:
        raise RuntimeError("PostgreSQL recovery check needs 40 GiB of workspace")
    with tempfile.TemporaryDirectory(dir=processed, prefix="pg-backup-") as tmp:
        workspace = Path(tmp)
        source = workspace / "capture"
        source.mkdir(mode=0o700)
        expected = capture_postgres(source)
        result = restic("backup", "--json", "--tag", "postgres-check", source, output=True)
        summaries = [item for item in map(json.loads, result.splitlines())
                     if item["message_type"] == "summary"]
        if len(summaries) != 1 or not summaries[0].get("snapshot_id"):
            raise RuntimeError("No unique PostgreSQL backup ID")
        snapshot = summaries[0]["snapshot_id"]
        print(f"Restoring PostgreSQL snapshot {snapshot}", flush=True)
        target = workspace / "readback"
        restic("restore", snapshot, "--verify", "--target", target)
        restored = target / source.relative_to("/")
        if json.loads((restored / COUNTS).read_text()) != expected:
            raise RuntimeError("Restored count manifest differs from capture")
        verify_postgres(restored)
