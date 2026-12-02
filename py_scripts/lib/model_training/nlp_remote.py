"""Dispatch qualitative model work through the verified Proxmox NLP node."""

import hashlib
import json
import os
import re
import shlex
import socket
import subprocess
import warnings
from contextlib import contextmanager
from pathlib import Path
from urllib.request import ProxyHandler, Request, build_opener
from uuid import uuid4

from py_scripts.lib.utils.env import load_repo_env

PVE_NODE = "pve-nlp"
CONTAINER_ID = "106"
CONTAINER = "llm-inference-new"
WORKER_NODE_ENV = "QUALITATIVE_NLP_VERIFIED_NODE"
MODEL_STORE_UUID = "9859cf41-6790-4f81-bf53-2e979c7cfba9"
MODEL_STORE_PROOF_ENV = "QUALITATIVE_NLP_VERIFIED_MODEL_STORE_UUID"
DEFAULT_CACHE_MOUNT = "/mnt/model-cache"


def require_nlp_worker():
    if (
        os.environ.get(WORKER_NODE_ENV) != PVE_NODE
        or socket.gethostname().split(".")[0] != CONTAINER
    ):
        raise RuntimeError("Qualitative model work must run through pve-nlp / CT 106")


def study_fingerprint(study_dir):
    digest = hashlib.sha256()
    for name in ("study.json", "private/examples.jsonl", "private/human_reference.csv"):
        with (study_dir / name).open("rb") as source:
            digest.update(bytes.fromhex(hashlib.file_digest(source, "sha256").hexdigest()))
    return digest.hexdigest()


def model_store_check(cache_mount):
    find_source = (
        '$1 ~ /^mp[0-9]+$/ { n = split($2, field, ","); '
        'for (i = 2; i <= n; i++) if (field[i] == "mp=" mount) print field[1] }'
    )
    extract_mount = shlex.join(["awk", "-F", ": ", "-v", f"mount={cache_mount}", find_source])
    return (
        f'cache_source=$(/usr/sbin/pct config {CONTAINER_ID} --current | {extract_mount}); '
        'case "$cache_source" in /*) ;; *) echo "Missing CT106 model-cache mapping" >&2; exit 69 ;; esac; '
        f'test "$(findmnt -rn -o UUID --target "$cache_source")" = {MODEL_STORE_UUID} || '
        '{ echo "CT106 model cache is not backed by the approved NLP filesystem" >&2; exit 69; }; '
    )


def worker_command(arguments, *, verify_store=False):
    load_repo_env()
    host = os.environ.get("INFERENCE_MACHINE_HOST", "192.168.1.161")
    user = os.environ.get("INFERENCE_MACHINE_SSH_USER", "root")
    worker_user = os.environ.get("INFERENCE_CONTAINER_SSH_USER", "jonathon")
    if not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9.-]*", host):
        raise ValueError("Invalid INFERENCE_MACHINE_HOST")
    if not all(re.fullmatch(r"[A-Za-z_][A-Za-z0-9_-]*", x) for x in (user, worker_user)):
        raise ValueError("Invalid Proxmox or CT 106 SSH user")
    checkout = Path(os.environ.get("QUALITATIVE_NLP_CODE_ROOT", ""))
    if not checkout.is_absolute():
        raise ValueError("Set QUALITATIVE_NLP_CODE_ROOT to the analytics checkout on CT 106")
    python = checkout / ".venv/bin/python"
    runner = checkout / "py_scripts/run/model_training/cp13.py"
    env = [f"{WORKER_NODE_ENV}={PVE_NODE}"]
    cache_mount = os.environ.get("QUALITATIVE_NLP_CACHE_MOUNT", DEFAULT_CACHE_MOUNT)
    if verify_store:
        env += [
            f"{MODEL_STORE_PROOF_ENV}={MODEL_STORE_UUID}",
            f"QUALITATIVE_NLP_CACHE_MOUNT={cache_mount}",
        ]
    worker = shlex.join([
        "/usr/sbin/runuser", "-u", worker_user, "--", "env", *env,
        str(python), str(runner), *arguments,
    ])
    ct_script = (
        f'test "$(hostname -s)" = {CONTAINER} || '
        '{ echo "Unexpected CT 106 hostname" >&2; exit 69; }; ' + f"exec {worker}"
    )
    host_script = (
        f'test "$(hostname -s)" = {PVE_NODE} || '
        '{ echo "Unexpected Proxmox node" >&2; exit 69; }; '
        + (model_store_check(cache_mount) if verify_store else "")
        + "exec " + shlex.join(["/usr/sbin/pct", "exec", CONTAINER_ID, "--", "/bin/sh", "-c", ct_script])
    )
    return [
        "ssh", "-T", "-o", "BatchMode=yes", "-o", "StrictHostKeyChecking=yes",
        "-o", "ConnectTimeout=8", "-o", "ServerAliveInterval=15", "-o",
        "ServerAliveCountMax=3", f"{user}@{host}", host_script,
    ]


def run_on_nlp(arguments, study_dir, *, capture=False, verify_store=False):
    command = worker_command(
        [*arguments, "--worker-study-sha256", study_fingerprint(study_dir)],
        verify_store=verify_store,
    )
    result = subprocess.run(command, capture_output=capture, text=True, check=False)
    if result.returncode:
        message = "Proxmox NLP command failed"
        if capture and result.stderr.strip():
            message += f": {result.stderr.strip()}"
        raise RuntimeError(f"{message} (exit {result.returncode})")
    return json.loads(result.stdout) if capture else None


def coordinator_request(action, run_token):
    request = Request(
        f"http://127.0.0.1:8000/internal/batches/{action}/{run_token}", method="POST"
    )
    with build_opener(ProxyHandler({})).open(request, timeout=8):
        pass


@contextmanager
def reserve_nlp_machine():
    """Protect the verified node from a cooperating inference shutdown."""
    require_nlp_worker()
    token = uuid4().hex + uuid4().hex
    coordinator_request("reserve", token)
    try:
        yield
    finally:
        try:
            coordinator_request("release", token)
        except OSError as exc:
            warnings.warn(f"CT 106 could not release reservation {token}: {exc}", stacklevel=2)
