"""Bridge the dashboard's long-lived flock across individual SSH pulses."""
import fcntl
import os
from pathlib import Path
import subprocess
import sys
import time

from .protocol import require, write


def token(path):
    # Dashboard stop.request appends request time and PID on following lines.
    try:
        with path.open() as stream:
            return stream.readline().strip()
    except FileNotFoundError:
        return None


def hold(job, control):
    with (control / "run.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        write(job / "locked", str(os.getpid()))
        try:
            while token(job.parent / "owner") == job.name and not (job / "receipt").exists():
                time.sleep(1)
        finally:
            (job / "locked").unlink(missing_ok=True)


def ensure_lock(job, control):
    unit = "sda-subtitle-control-" + job.name
    pid = subprocess.check_output(
        ["systemctl", "--user", "show", unit, "-p", "MainPID", "--value"],
        timeout=3, text=True).strip()
    if pid != "0" and token(job / "locked") == pid:
        return
    (job / "locked").unlink(missing_ok=True)
    subprocess.run([
        "systemd-run", "--user", "--quiet", "--collect", "--unit", unit,
        "--working-directory", str(Path.cwd()), "-p", "UMask=0077",
        sys.executable, "-B", "-m", "py_scripts.run.subtitle_control_lock", str(job), str(control),
    ], check=True, timeout=5)
    for _ in range(30):
        if token(job / "locked"):
            return
        time.sleep(.1)
    require(False)
