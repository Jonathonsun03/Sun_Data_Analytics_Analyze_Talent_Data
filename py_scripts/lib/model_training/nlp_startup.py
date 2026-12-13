"""Wake the NLP host and wait for the authenticated qualitative worker."""

import math
import os
import re
import shlex
import subprocess
import sys
import time

HOST_UNREACHABLE = (
    "connection timed out", "operation timed out", "no route to host",
    "network is unreachable", "connection refused", "connection reset by peer",
)


def ssh_command(target):
    return [
        "ssh", "-T", "-o", "BatchMode=yes", "-o", "StrictHostKeyChecking=yes",
        "-o", "ConnectTimeout=8", "-o", "ServerAliveInterval=15",
        "-o", "ServerAliveCountMax=3", target,
    ]


def verify_hostname(expected, label):
    message = shlex.quote(f"Unexpected {label} hostname")
    return f'test "$(hostname -s)" = {shlex.quote(expected)} || {{ echo {message} >&2; exit 69; }}; '


def probe(ssh, command, timeout):
    try:
        result = subprocess.run(
            [*ssh, command], capture_output=True, text=True, timeout=timeout,
            env={**os.environ, "LC_ALL": "C"}, check=False,
        )
    except subprocess.TimeoutExpired:
        return 255, "Connection timed out"
    return result.returncode, result.stderr.strip() or result.stdout.strip()


def host_needs_wake(result):
    status, detail = result
    if status == 0:
        return False
    if status == 255 and any(reason in detail.lower() for reason in HOST_UNREACHABLE):
        return True
    raise RuntimeError(f"Could not authenticate or verify the Proxmox NLP host: {detail or status}")


def wake_nlp_host(timeout):
    mac = os.environ.get("INFERENCE_MACHINE_MAC", "").strip()
    if not re.fullmatch(r"(?:[0-9a-fA-F]{2}:){5}[0-9a-fA-F]{2}", mac):
        raise ValueError("Set INFERENCE_MACHINE_MAC to the NLP host's Wake-on-LAN address.")
    relay = os.environ.get("INFERENCE_MACHINE_WAKE_SSH_TARGET", "").strip()
    command = ["wakeonlan", mac]
    if relay:
        if not re.fullmatch(r"(?:[A-Za-z_][A-Za-z0-9_-]*@)?[A-Za-z0-9][A-Za-z0-9.-]*", relay):
            raise ValueError("INFERENCE_MACHINE_WAKE_SSH_TARGET must be an SSH host or user@host.")
        command = [*ssh_command(relay), shlex.join(command)]
    print(f"Sending Wake-on-LAN to the NLP host via {relay or 'the local machine'}.", file=sys.stderr)
    try:
        result = subprocess.run(command, capture_output=True, text=True, timeout=timeout, check=False)
    except FileNotFoundError as exc:
        raise RuntimeError("Install wakeonlan on the sender or configure a Wake-on-LAN SSH relay.") from exc
    except subprocess.TimeoutExpired as exc:
        raise RuntimeError("Timed out while sending Wake-on-LAN.") from exc
    if result.returncode:
        raise RuntimeError(f"Wake-on-LAN failed: {result.stderr.strip() or result.stdout.strip()}")


def container_start_command(node, container_id, container):
    pct = "/usr/sbin/pct"
    status = f"{pct} status {container_id}"
    container_check = verify_hostname(container, f"CT {container_id}") + "true"
    return (
        verify_hostname(node, "Proxmox NLP")
        + f'state=$({status}) || exit 75; '
        + f'case "$state" in "status: running") ;; "status: stopped") '
        + f'{pct} start {container_id} || test "$({status})" = "status: running" || exit 75;; '
        + '*) exit 75;; esac; '
        + "exec " + shlex.join([pct, "exec", container_id, "--", "/bin/sh", "-c", container_check])
    )


def ensure_nlp_ready(ssh, node, container_id, container):
    timeout = float(os.environ.get("INFERENCE_MACHINE_BOOT_TIMEOUT_SEC", "180"))
    if not math.isfinite(timeout) or timeout <= 0:
        raise ValueError("INFERENCE_MACHINE_BOOT_TIMEOUT_SEC must be a positive number.")
    host_check = verify_hostname(node, "Proxmox NLP") + "true"
    if host_needs_wake(probe(ssh, host_check, min(timeout, 10))):
        wake_nlp_host(min(timeout, 15))
    deadline = time.monotonic() + timeout
    # The container command also verifies the node before attempting a start.
    command = container_start_command(node, container_id, container)
    detail = ""
    while (remaining := deadline - time.monotonic()) > 0:
        status, detail = probe(ssh, command, remaining)
        if status == 0:
            return
        if status == 69:
            raise RuntimeError(f"Could not verify the NLP worker: {detail or status}")
        if status == 255:
            host_needs_wake((status, detail))
        time.sleep(max(0, min(deadline - time.monotonic(), 3)))
    raise RuntimeError(f"Timed out waiting for {node} and CT {container_id}: {detail or 'startup incomplete'}")
