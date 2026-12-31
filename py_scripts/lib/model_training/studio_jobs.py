"""Single-flight local Studio jobs. Only the authenticated CT worker fits models."""

import fcntl
import json
import os
import subprocess
import sys
from datetime import datetime, timezone

from py_scripts.lib.model_training.studio_baseline import RUN_ID, validate_baseline
from py_scripts.lib.utils.paths import processed_root

ACTIVE = {"queued", "running", "comparing"}


def folder():
    return processed_root() / "model_training" / "human_reviews" / "studio-jobs-v1"


def record(job, status, message, write):
    job["status"] = status
    now = datetime.now(timezone.utc).isoformat()
    job["events"].append(dict(time=now, message=message))
    write(folder() / (job["key"] + ".json"), job)


def acquire(lock):
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        return True
    except BlockingIOError:
        return False


def recent_jobs(write):
    directory = folder()
    if not directory.exists():
        return {"jobs": []}
    with (directory / ".lock").open("a") as lock:
        idle = acquire(lock)
        paths = sorted(directory.glob("*.json"), reverse=True)[:10]
        jobs = [json.loads(path.read_text()) for path in paths]
        if idle and jobs and jobs[0]["status"] in ACTIVE:
            record(jobs[0], "interrupted", "Worker stopped. Verify CT 106 before retrying.", write)
    return {"jobs": jobs}


def submit(state, data, write):
    from py_scripts.lib.model_training import studio_encoder

    encoder = data.get("confirm") == studio_encoder.CONFIRM
    if encoder:
        settings = studio_encoder.settings_for(state, data)
    else:
        validate_baseline(state, data)
    directory = folder()
    directory.mkdir(parents=True, exist_ok=True)
    with (directory / ".lock").open("a") as lock:
        if not acquire(lock):
            raise ValueError("Another Studio job is active. Check the training monitor.")
        previous = max(directory.glob("*.json"), default=None)
        if previous:
            last = json.loads(previous.read_text())
            if last["status"] in ACTIVE:
                record(last, "interrupted", "Worker stopped before completion.", write)
        key = datetime.now(timezone.utc).strftime("%Y%m%d%H%M%S%f")
        job = dict(key=key, study=state["id"], name=state["config"]["name"],
                   revision=state["revision"], run=RUN_ID, events=[])
        if encoder:
            job.update(run="cp13-studio-bert-"+key, settings=settings)
            study_dir = directory.parent / "studio-v1" / state["id"]
            studio_encoder.prepare(study_dir, state, settings, job["run"], write)
        record(job, "queued", "Request saved. Starting the local worker.", write)
        # The child inherits the same open file description, keeping the lock
        # across CLI exit and releasing it automatically even on worker death.
        try:
            subprocess.Popen(
                [sys.executable, "-m", "py_scripts.run.model_training.studio_review",
                 "--job", key, str(lock.fileno())],
                stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                start_new_session=True, pass_fds=(lock.fileno(),),
            )
        except OSError:
            record(job, "failed", "Local worker could not start. Check Studio configuration.", write)
    return {"jobs": [job]}


def execute(key, fd, process, write):
    if len(key) != 20 or not key.isdigit():
        raise ValueError("Invalid job.")
    directory = folder()
    if not os.path.samestat(os.fstat(fd), (directory / ".lock").stat()):
        raise ValueError("Missing job lock.")
    fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
    job = json.loads((directory / (key + ".json")).read_text())
    if job["status"] != "queued" or job["key"] != key or job["run"] not in (RUN_ID, "cp13-studio-bert-"+key):
        raise ValueError("No pending job.")
    common = dict(id=job["study"], revision=job["revision"])
    try:
        if job["run"] == RUN_ID:
            record(job, "running", "CT 106 checks the saved CPU baseline and trains it only if missing.", write)
            process(dict(common, action="baseline", confirm=RUN_ID))
        else:
            from py_scripts.lib.model_training.studio_encoder import train
            progress = lambda message: record(job, "running", message, write)
            progress("Checking the CP13 snapshot, GPU and pinned ModernBERT-base checkpoint.")
            study_dir = directory.parent / "studio-v1" / job["study"]
            train(study_dir, job, progress, write)
        record(job, "comparing", "Model verified. Comparing predictions with locked validation decisions.", write)
        report = process(dict(common, action="report", run=job["run"]), job_report=True)
        model = next((r for r in report["models"] if r["variant"] == job["run"]), None)
        if model is None:
            raise ValueError("No eligible comparison. Check locked validation decisions.")
        job.update(comparison_revision=report.get("comparison_revision", job["revision"]),
                   lines=model["machine"]["n"], kappa=model["machine"]["kappa"])
        record(job, "completed", "Validation comparison saved. Open Model evaluation to inspect it.", write)
    except ValueError as error:
        record(job, "failed", str(error), write)
    except Exception:
        record(job, "failed", "Worker error. Check Studio storage and CT 106 before retrying.", write)
