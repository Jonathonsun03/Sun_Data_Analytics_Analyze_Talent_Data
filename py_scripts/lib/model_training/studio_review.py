"""Local, single-reviewer studies. Keep queue identities and source rows server-side."""

import fcntl
from bisect import bisect_right
import json
import re
import uuid
from datetime import datetime, timezone
from pathlib import Path
from tempfile import NamedTemporaryFile

from py_scripts.lib.model_training.studio_notes import append_note
from py_scripts.lib.model_training.studio_splits import queue_manifest
from py_scripts.lib.model_training.studio_reliability import schedule
from py_scripts.lib.model_training.studio_recheck import create_recheck, recheck_result
from py_scripts.lib.model_training.studio_reports import checkpoint, locked_sample, reliability, report
from py_scripts.lib.model_training.studio_library import library
from py_scripts.lib.model_training.studio_training import study_examples, training_inventory
from py_scripts.lib.model_training.studio_progress import enrich_report, set_criteria, study_summary
from py_scripts.lib.model_training.studio_sample import frozen_rubric, sample
from py_scripts.lib.talent_lifecycle.policy import require_allowed
from py_scripts.lib.utils.paths import processed_root


def write(path, data):
    with NamedTemporaryFile("w", dir=path.parent, delete=False) as tmp:
        try:
            json.dump(data, tmp, allow_nan=False)
            tmp.flush()
            Path(tmp.name).replace(path)
        finally:
            Path(tmp.name).unlink(missing_ok=True)


def create(root, config):
    for key, low, high in [("size", 10, 100), ("repeat", 0, 25),
                           ("seed", 0, 4294967295)]:
        if type(config[key]) is not int or not low <= config[key] <= high:
            raise ValueError("Invalid study settings.")
    config.setdefault("batches", 1)
    if type(config["batches"]) is not int or config["batches"] < 1:
        raise ValueError("Choose at least one batch.")
    if config["window"] not in (4, 8, 12, 20) or not config["name"].strip():
        raise ValueError("Choose a study name and context window.")
    if config["rubric"] == "published":
        config["rubric"] = frozen_rubric()
    elif not config["rubric"]["definition"].strip():
        raise ValueError("Enter the coding rule for this study.")
    items, channels = sample(config)
    for code, channel in channels:
        require_allowed(code, channel)
    order = schedule(len(items), config["repeat"], config["seed"])
    manifest = queue_manifest(config, items, order, batch_edges(order, config["size"]))
    directory = root / uuid.uuid4().hex
    directory.mkdir(parents=True, mode=0o700)
    edges = manifest["edges"]
    start = 0
    for batch, end in enumerate(edges):
        write(directory / f"batch-{batch}.json", [items[i] for i in order[start:end]])
        start = end
    write(directory / "sample.json", manifest)
    state = dict(id=directory.name, config=config, channels=channels, revision=0,
                 created=datetime.now(timezone.utc).isoformat(), locked=False,
                 answers=[None] * len(order), cursor=0)
    write(directory / "review.json", state)
    return directory


def change(state, data):
    if state["locked"] or data["revision"] != state["revision"]:
        raise ValueError("Study locked or changed. Reopen the study.")
    answers = state["answers"]
    if data["action"] == "lock":
        if any(not a or a["value"] == "?" for a in answers):
            raise ValueError("Resolve all decisions before locking.")
        state["locked"] = True
    else:
        index = data["index"]
        if type(index) is not int or not 0 <= index < len(answers):
            raise ValueError("Unknown position.")
        if answers[index] and answers[index].get("locked"):
            raise ValueError("This original batch is locked.")
        if data["value"] not in ("0", "1", "?") or len(data["note"]) > 2000:
            raise ValueError("Invalid answer.")
        answers[index] = dict(value=data["value"], note=data["note"],
                              saved=datetime.now(timezone.utc).isoformat())
        positions = [(index + i + 1) % len(answers) for i in range(len(answers))]
        unsure = next((i for i in positions if answers[i] and answers[i]["value"] == "?"), index)
        state["cursor"] = next((i for i in positions if answers[i] is None), unsure)
    state["revision"] += 1


def batch_edges(order, size):
    edges = []
    unique = 0
    for i, key in enumerate(order):
        if key == unique:
            if unique and unique % size == 0:
                edges.append(i)
            unique += 1
    return edges + [len(order)]


def display(directory, state, position=None):
    sample_data = json.loads((directory / "sample.json").read_text())
    order = sample_data["order"]
    window = state["config"]["window"]
    position = state["cursor"] if position is None else position
    if type(position) is not int or not 0 <= position < len(order):
        raise ValueError("Unknown position.")
    edges = sample_data.get("edges") or batch_edges(order, state["config"]["size"])
    batch = bisect_right(edges, position)
    start = edges[batch - 1] if batch else 0
    if "items" in sample_data:  # Original single-file studies.
        items = [sample_data["items"][i] for i in order[start:edges[batch]]]
    else:
        items = json.loads((directory / f"batch-{batch}.json").read_text())
    state["comparable"] = (not state.get("parent") and state["config"].get("split") in ("validation", "mixed")
                           and state["config"]["dataset"].get("source") == "cp13"
                           and bool(state["config"]["dataset"].get("checksum"))
                           and state["config"]["rubric"] == frozen_rubric())
    if state["comparable"] and not state.get("parent"):
        from py_scripts.lib.model_training.studio_splits import positions
        primary, _, _ = locked_sample(state, sample_data)
        state["lockedTraining"] = len(positions(state, sample_data, primary, "train"))
    state.update(edges=edges, start=start, cursor=position)
    state["rows"] = [
        dict(text=item["text"], speaker=item["speaker"], timecode=item["timecode"],
             streamer=item["streamer"], context=item["context"][-window:])
        for item in items
    ]
    if state["locked"] and state.get("parent"):
        state["results"] = recheck_result(sample_data, state["answers"])
    elif state["locked"]:
        sample_data["edges"] = edges
        _, pairs, _ = locked_sample(state, sample_data)
        state["results"] = reliability(pairs, state["answers"])
    return state


def study_report(directory, state, manifest, data):
    root = directory.parent
    result = dict(models=[], eligible=False)
    if not state.get("parent") and not data.get("human"):
        result = report(directory, state, manifest, data, write)
    if data.get("training"):
        saved = library(root.parent / "studio-library-v1", {}, write)
        result["datasets"] = training_inventory(root, state["config"], saved)
        if not state.get("parent") and not result["datasets"][0]["compatible"]:
            examples = study_examples(directory, state, manifest, result["datasets"][0])
            result["studyLabels"] = {
                role: dict(n=len(rows), yes=sum(label for _, label in rows))
                for role, rows in examples.items()
            }
    aliases = directory / "model-names.json"
    result["aliases"] = json.loads(aliases.read_text()) if aliases.exists() else {}
    return enrich_report(directory, state, manifest, result)


def finish_append(directory, transaction):
    # Replayable under the study lock if the processor stops between writes.
    write(directory / "sample.json", transaction["manifest"])
    write(directory / "review.json", transaction["state"])
    (directory / ".append.json").unlink()


def append_batch(directory, state, data):
    if (state.get("parent") or state.get("archived")
            or data.get("revision") != state["revision"]):
        raise ValueError("Study closed or changed. Reopen an active original study.")
    size = data.get("size")
    if type(size) is not int or not 10 <= size <= 100:
        raise ValueError("Choose 10 to 100 unique messages.")
    if state["locked"]:
        if data.get("continueLocked") is not True:
            raise ValueError("Confirm continuation of the locked study.")
        for answer in state["answers"]:
            answer["locked"] = True
        state["locked"] = False
    if not all(a and a.get("locked") for a in state["answers"]):
        raise ValueError("Finish and lock the existing batches first.")
    config = state["config"]
    manifest = json.loads((directory / "sample.json").read_text())
    order = manifest["order"]
    edges = manifest.setdefault("edges", batch_edges(order, config["size"]))
    if "items" in manifest or len(order) != len(state["answers"]):
        raise ValueError("This legacy sample cannot be extended safely.")
    seen = set()
    for index in range(len(edges)):
        rows = json.loads((directory / f"batch-{index}.json").read_text())
        seen.update((row["video"], row["id"]) for row in rows)
    offset = len(seen)
    if set(order) != set(range(offset)):
        raise ValueError("Inconsistent sample identities. No messages added.")
    draw_config = dict(config, size=size, batches=1, seed=config["seed"] + offset)
    items, channels = sample(draw_config, seen=seen)
    if not items:
        raise ValueError("All eligible messages have been coded. Your batches are saved.")
    local = schedule(len(items), config["repeat"], draw_config["seed"])
    fresh = queue_manifest(config, items, local, [len(local)])
    if "roles" in fresh:
        manifest["roles"].extend(fresh["roles"])
    state["cursor"] = len(order)
    order.extend(offset + i for i in local)
    state["answers"].extend([None] * len(local))
    state["channels"] = sorted(set(map(tuple, state["channels"])).union(map(tuple, channels)))
    state["revision"] += 1
    state["updated"] = datetime.now(timezone.utc).isoformat()
    write(directory / f"batch-{len(edges)}.json", [items[i] for i in local])
    edges.append(len(order))
    config.update(size=size, batches=len(edges))
    transaction = dict(manifest=manifest, state=state)
    write(directory / ".append.json", transaction)
    finish_append(directory, transaction)


def process(data, *, job_report=False):
    root = processed_root() / "model_training" / "human_reviews" / "studio-v1"
    action = data["action"]
    if action == "jobs":
        from py_scripts.lib.model_training.studio_jobs import recent_jobs
        return recent_jobs(write)
    if action == "library":
        return library(root.parent / "studio-library-v1", data, write)
    if action == "count":
        return {"available": sample(data["config"], count_only=True)}
    if action == "list":
        studies = [study_summary(path) for path in root.glob("*/review.json")]
        studies.sort(key=lambda s: (s["updated"], s["id"]), reverse=True)
        return {"published": frozen_rubric(), "studies": studies}
    if action == "create":
        directory = create(root, data["config"])
    elif action in ("nameModel", "append", "enqueue", "note", "baseline", "open", "save", "lock", "checkpoint", "target", "report", "recheck", "archive", "criteria") and re.fullmatch("[a-f0-9]{32}", data["id"]):
        directory = root / data["id"]
    else:
        raise ValueError("Unknown study request.")
    with (directory / ".lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        pending_file = directory / ".append.json"
        if pending_file.exists():
            finish_append(directory, json.loads(pending_file.read_text()))
        path = directory / "review.json"
        state = json.loads(path.read_text())
        for code, channel in state["channels"]:
            require_allowed(code, channel)
        if action == "nameModel":
            from py_scripts.lib.model_training.studio_reports import RUNS
            run, name = data.get("run"), data.get("name")
            if state.get("parent") or state["revision"] != data.get("revision"):
                raise ValueError("Reopen the study before naming a model.")
            if not isinstance(name, str) or len(name) > 64 or not isinstance(run, str):
                raise ValueError("Use up to 64 characters for the model name.")
            if run in RUNS:
                from py_scripts.lib.model_training.studio_progress import history
                if not any(row["variant"] == run for row in history(directory)):
                    raise ValueError("Choose a saved model.")
            elif not (re.fullmatch(r"cp13-studio-bert-[0-9]{20}", run)
                      and (directory / (run + ".verified.json")).is_file()):
                raise ValueError("Choose a verified model.")
            path = directory / "model-names.json"
            names = json.loads(path.read_text()) if path.exists() else {}
            if names.get(run, "") != data.get("previous"):
                raise ValueError("Name changed. Reopen the study to refresh.")
            if name.strip():
                names[run] = name.strip()
            else:
                names.pop(run, None)
            write(path, names)
            return dict(aliases=names)
        if action == "append":
            append_batch(directory, state, data)
        if action == "enqueue":
            from py_scripts.lib.model_training.studio_jobs import submit
            if data.get("confirm") != "cp13-studio-tfidf-001" or state["config"]["split"] == "mixed":
                manifest = json.loads((directory / "sample.json").read_text())
                manifest.setdefault("edges", batch_edges(manifest["order"], state["config"]["size"]))
                if not report(directory, state, manifest, {}, write)["eligible"]:
                    raise ValueError("Lock validation decisions before training.")
            return submit(state, data, write)
        if action == "note":
            return append_note(directory, state, data, write)
        if action == "baseline":
            from py_scripts.lib.model_training.studio_baseline import run_baseline
            fcntl.flock(lock, fcntl.LOCK_UN)
            return run_baseline(state, data)
        if action == "criteria":
            if data.get("revision") != state["revision"] or state.get("parent"):
                raise ValueError("Reopen the original study before changing criteria.")
            set_criteria(state, data["criteria"])
        if action == "archive":
            if data.get("revision") != state["revision"] or type(data.get("archived")) is not bool:
                raise ValueError("Study changed. Reopen it before changing its archive status.")
            state["archived"] = data["archived"]
            state["revision"] += 1
        if action in ("report", "checkpoint", "target", "recheck"):
            # Only the internal comparison may follow edits during training.
            # Resolve the locked validation set under this study's exclusive lock.
            if job_report and action == "report":
                data = dict(data, revision=state["revision"])
            if data.get("revision") != state["revision"]:
                raise ValueError("Study changed. Reopen it to see the latest decisions.")
            manifest = json.loads((directory / "sample.json").read_text())
            if "edges" not in manifest:
                manifest["edges"] = batch_edges(manifest["order"], state["config"]["size"])
            if action == "recheck":
                child = create_recheck(directory, state, manifest, data["count"], write)
                return display(child, json.loads((child / "review.json").read_text()))
            if action == "report":
                result = study_report(directory, state, manifest, data)
                if job_report:
                    result["comparison_revision"] = state["revision"]
                return result
            if state.get("parent") and action == "checkpoint":
                raise ValueError("Lock the entire recheck to reveal agreement.")
            checkpoint(state, manifest["edges"], data)
            if action == "checkpoint" and data.get("advance"):
                end = manifest["edges"][data["batch"]]
                pending = [i for i, a in enumerate(state["answers"]) if not a or not a.get("locked")]
                state["cursor"] = next((i for i in pending if i >= end), pending[0] if pending else end - 1)
        if action in ("save", "lock"):
            change(state, data)
        if action in ("save", "lock", "archive", "checkpoint", "target", "criteria"):
            state["updated"] = datetime.now(timezone.utc).isoformat()
            write(path, state)
        if action == "save":
            if not data.get("start", 0) <= state["cursor"] < data.get("end", 0):
                return display(directory, state)
            return dict(revision=state["revision"], cursor=state["cursor"],
                        answer=state["answers"][data["index"]])
        return display(directory, state, data.get("position"))
