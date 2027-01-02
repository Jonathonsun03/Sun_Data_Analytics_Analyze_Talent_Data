"""Bounded subtitle-v1 transport. Never interpret a client-provided path or SQL."""
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

LIMIT = 256 * 1024**2
TABLES = ("text.subtitle_sentence_units", "ops.subtitle_reconstruction_blocks",
          "ops.subtitle_backfill_attempts", "ops.pipeline_runs")
NAMES = ("sentences", "blocks", "attempts", "runs")
KEYS = ("sentence_unit_key", "reconstruction_block_key", "attempt_id", "pipeline_run_id")
COMMAND = re.compile(r"subtitle-v1 (claim|snapshot|status|submit) ([0-9a-f]{32})")


def require(condition):
    if not condition:
        raise ValueError("Rejected subtitle exchange")


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def write(path, value, mode=0o600):
    data = value if isinstance(value, str) else json.dumps(value, separators=(",", ":"))
    with tempfile.NamedTemporaryFile(dir=path.parent, mode="w", delete=False) as out:
        out.write(data + "\n")
        out.flush()
        os.fchmod(out.fileno(), mode)
        os.fsync(out.fileno())
    os.replace(out.name, path)
    fd = os.open(path.parent, os.O_DIRECTORY)
    try:
        os.fsync(fd)
    finally:
        os.close(fd)


def read(path):
    return json.loads(path.read_bytes())


def line(stream):
    data = stream.readline(65536)
    require(data.endswith(b"\n") and len(data) < 65536)
    parsed = json.loads(data.decode("utf8"))
    require(type(parsed) is dict)
    return data, parsed


def packet(stream, work, manifest):
    header, meta = line(stream)
    require(set(meta) == {"v", "id", "source_sha256", "db_sha256", "exit", "parts"})
    require(all(meta[k] == manifest[k] for k in ("v", "id", "db_sha256", "source_sha256")))
    require(type(meta["exit"]) is int and -128 <= meta["exit"] <= 255)
    parts = meta["parts"]
    require(type(parts) is list and len(parts) == 4)
    total = len(header)
    whole = hashlib.sha256(header)
    for i, (table, part) in enumerate(zip(TABLES, parts), 1):
        require(set(part) == {"table", "bytes", "sha256"} and part["table"] == table)
        left = part["bytes"]
        require(type(left) is int and 0 < left <= LIMIT - total)
        total += left
        sha = hashlib.sha256()
        with (work / f"{i}.parquet").open("xb") as output:
            while left:
                chunk = stream.read(min(left, 1024**2))
                require(chunk)
                sha.update(chunk)
                whole.update(chunk)
                output.write(chunk)
                left -= len(chunk)
        require(sha.hexdigest() == part["sha256"])
    require(not stream.read(1))
    return whole.hexdigest(), meta["exit"]


def adapter(action, folder, *args):
    subprocess.run(
        ["/usr/bin/Rscript", "--vanilla", "r_scripts/run/Subtitle_clean/subtitle_exchange.R",
         action, str(folder), *args], timeout=175, check=True,
        stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
    )
