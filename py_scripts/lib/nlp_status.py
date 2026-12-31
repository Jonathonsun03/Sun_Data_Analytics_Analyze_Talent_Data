"""Sample pve-nlp in one authenticated read-only SSH session."""

import json
import os
import re
import subprocess

from py_scripts.lib.model_training.nlp_remote import PVE_NODE
from py_scripts.lib.model_training.nlp_startup import ssh_command, verify_hostname


def sample_host():
    """Runs on Proxmox. Never return arguments, paths, users or GPU identifiers."""
    import csv
    import json
    import os
    import re
    import subprocess
    import time
    from pathlib import Path

    def query(kind, fields):
        try:
            output = subprocess.check_output(
                ["nvidia-smi", "--query-" + kind + "=" + fields, "--format=csv,noheader,nounits"],
                timeout=2, text=True, stderr=subprocess.DEVNULL,
            )
            return list(csv.reader(output.splitlines(), skipinitialspace=True))
        except (OSError, subprocess.SubprocessError):
            return None

    def counters():
        values = list(map(int, Path("/proc/stat").read_text().splitlines()[0].split()[1:9]))
        tasks = {}
        for path in Path("/proc").glob("[0-9]*/stat"):
            try:
                fields = path.read_text().rsplit(")", 1)[1].split()
                tasks[(path.parent.name, fields[19])] = int(fields[11]) + int(fields[12])
            except (OSError, IndexError, ValueError):
                continue
        return sum(values), sum(values[3:5]), tasks

    def label(pid):
        try:
            proc = Path("/proc") / pid
            args = (proc / "cmdline").read_bytes().split(b"\0")
            name = (proc / "comm").read_text().strip()
            if name.startswith(("python", "Rscript", "R")):
                if args[1:2] == [b"-m"] and len(args) > 2:
                    name = args[2].decode(errors="replace")
                elif len(args) > 1 and args[1].endswith((b".py", b".R")):
                    name = os.path.basename(os.fsdecode(args[1]))
            return re.sub(r"[^a-zA-Z0-9_.+-]", "", name)[:60] or "process"
        except OSError:
            return "process"

    total, idle, before = counters()
    time.sleep(1)
    end, rest, after = counters()
    cores = os.cpu_count() or 1
    ticks = max(1, end - total)
    usage = sorted(((round(100 * cores * (value - before[key]) / ticks), key[0])
                    for key, value in after.items() if key in before), reverse=True)
    data = {"cpu": round(100 * (1 - (rest - idle) / ticks)), "cores": cores,
            "tasks": [f"{label(pid)} ({load}%)" for load, pid in usage[:5] if load >= 5],
            "gpus": [], "sampled": int(time.time())}
    cards = query("gpu", "uuid,name,utilization.gpu,memory.free,memory.total")
    apps = query("compute-apps", "gpu_uuid,pid,used_memory")
    for uuid, name, busy, free, size in cards or []:
        jobs = None if apps is None else [
            f"{label(pid)} ({memory} MiB)" for card, pid, memory in apps if card == uuid
        ][:8]
        data["gpus"].append(dict(name=name, busy=busy, free=free, size=size, jobs=jobs))
    print(json.dumps(data))


def status():
    import inspect

    host = os.environ.get("INFERENCE_MACHINE_HOST", "192.168.1.161")
    user = os.environ.get("INFERENCE_MACHINE_SSH_USER", "root")
    if not re.fullmatch(r"[\w.-]+", host) or not re.fullmatch(r"[a-zA-Z_][\w-]*", user):
        raise ValueError("Invalid SSH target")
    command = verify_hostname(PVE_NODE, "Proxmox NLP") + "exec python3 -"
    try:
        result = subprocess.run(
            [*ssh_command(f"{user}@{host}"), command], timeout=8, capture_output=True,
            text=True, input=inspect.getsource(sample_host) + "\nsample_host()\n", check=True,
        )
        return json.loads(result.stdout)
    except (OSError, subprocess.SubprocessError, ValueError):
        return {"unavailable": True}
