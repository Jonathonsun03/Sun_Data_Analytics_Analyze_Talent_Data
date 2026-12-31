"""Study checkpoints and read-only views of locked decisions and saved CT results."""

import hashlib
import json
import re
import subprocess
from datetime import datetime, timezone

from py_scripts.lib.model_training.studio_splits import positions
from py_scripts.lib.model_training.studio_reliability import agreement
from py_scripts.lib.model_training.studio_sample import frozen_rubric
from py_scripts.lib.model_training.studio_baseline import RUN_ID

# Preserve the separate validation sweep cutoff recorded in the CP13 review on 2026-12-29.
RUNS = {"cp13-round3-001-control": None, "cp13-round4-large-002": None,
        "cp13-round4-large-002@sweep": 0.10906197875738144, RUN_ID: None}


def finalized(state, answer):
    return bool(answer and answer["value"] in ("0", "1") and
                (state["locked"] or answer.get("locked")))


def checkpoint(state, edges, data):
    if state["revision"] != data["revision"] or state["locked"]:
        raise ValueError("Study locked or changed. Reopen it first.")
    if data["action"] == "target":
        target = data["target"]
        if type(target) is not int or not 1 <= target <= len(edges):
            raise ValueError("Choose a target within the available batches.")
        kappa = data.get("kappa")
        if kappa is not None and (type(kappa) not in (int, float) or not -1 <= kappa <= 1):
            raise ValueError("Choose a kappa target from -1 to 1.")
        state["target"] = target
        state["kappaTarget"] = kappa
    else:
        batch = data["batch"]
        if type(batch) is not int or not 0 <= batch < len(edges):
            raise ValueError("Unknown batch.")
        answers = state["answers"][edges[batch-1] if batch else 0:edges[batch]]
        if any(not a or a["value"] not in ("0", "1") for a in answers):
            raise ValueError("Resolve every decision in this batch first.")
        for answer in answers:
            answer["locked"] = True
    state["revision"] += 1


def locked_sample(state, sample):
    first, primary, pairs = {}, [], []
    answers = state["answers"]
    batches = []
    start = 0
    for batch, end in enumerate(sample["edges"]):
        if all(finalized(state, a) for a in answers[start:end]):
            batches.append(batch + 1)
        start = end
    for i, key in enumerate(sample["order"]):
        original = first.setdefault(key, i)
        if not finalized(state, answers[original]):
            continue
        if original == i:
            primary.append(i)
        elif finalized(state, answers[i]):
            pairs.append((original, i))
    return primary, pairs, batches


def selected_rows(directory, sample, positions):
    wanted = set(positions)
    rows = {}
    start = 0
    for batch, end in enumerate(sample["edges"]):
        indices = [i for i in range(start, end) if i in wanted]
        if indices:
            if "items" in sample:
                rows.update({i: sample["items"][sample["order"][i]] for i in indices})
            else:
                page = json.loads((directory / f"batch-{batch}.json").read_text())
                rows.update({i: page[i-start] for i in indices})
        start = end
    return rows


def reliability(pairs, answers):
    keys = [i for i, _ in enumerate(pairs) for _ in range(2)]
    scores = agreement(keys, [answers[i] for pair in pairs for i in pair])
    scores["differences"] = [[a,b] for a,b in pairs if answers[a]["value"] != answers[b]["value"]]
    return scores


def comparison(directory, config, labels, run, evaluate, write, groups=None):
    identity = json.dumps([config["dataset"]["checksum"], run, list(labels.items())])
    key = hashlib.sha256(identity.encode()).hexdigest()
    path = directory / f"comparison-{key}.json"
    if path.exists():
        return json.loads(path.read_text())
    if not evaluate:
        return None
    from py_scripts.lib.model_training.review_compare import compare_locked

    try:
        result = compare_locked(config["dataset"]["checksum"], labels, run.split("@")[0], RUNS.get(run), groups)
    except (RuntimeError, OSError, subprocess.SubprocessError, ValueError) as exc:
        raise ValueError("CT 106 comparison unavailable. Check the worker, study and saved run. Decisions are safe.") from exc
    if result["run"] != run.split("@")[0] or result["machine"]["n"] != len(labels):
        raise ValueError("Comparison does not match this study.")
    result.update(created=datetime.now(timezone.utc).isoformat(), sample=key, variant=run)
    write(path, result)
    return result


def stream_interval(truth, predictions, videos):
    """Percentile interval by resampling whole streams with replacement."""
    from random import Random
    cells = {}
    for y, pred, video in zip(truth, predictions, videos, strict=True):
        cells.setdefault(video, [0]*4)[2*int(y)+int(pred)] += 1
    if len(cells) < 2:
        return None
    rng = Random(13)
    groups = list(cells.values())
    scores = []
    for _ in range(1000):
        a,b,c,d = map(sum, zip(*rng.choices(groups, k=len(groups))))
        n = a+b+c+d
        expected = (a+b)*(a+c)+(c+d)*(b+d)
        if n*n != expected:
            scores.append(((a+d)*n-expected)/(n*n-expected))
    if len(scores) < 950:
        return None
    scores.sort()
    return [scores[int(len(scores)*q)] for q in (.025,.975)]


def report(directory, state, sample, data, write):
    config, answers = state["config"], state["answers"]
    primary, pairs, batches = locked_sample(state, sample)
    result = dict(batches=batches, primary=len(primary), human=reliability(pairs, answers),
                  models=[], eligible=False)
    dataset = config.get("dataset", {})
    primary = positions(state, sample, primary, "validation")
    if (not primary or dataset.get("source") != "cp13"
            or not dataset.get("checksum") or config["rubric"] != frozen_rubric()):
        return result
    rows = selected_rows(directory, sample, primary)
    labels = {rows[i]["id"]: int(answers[i]["value"]) for i in primary}
    if len(labels) != len(primary):
        raise ValueError("Duplicate message IDs in the reference set.")
    result["eligible"] = True
    result["positions"] = primary
    groups = []
    batch = 0
    for index in primary:
        while sample["edges"][batch] <= index:
            batch += 1
        groups.append(batch + 1)
    result["iterations"] = {}
    for path in directory.glob("cp13-studio-bert-*.verified.json"):
        iteration = json.loads(path.read_text())
        run = iteration["run"]
        if re.fullmatch(r"cp13-studio-bert-[0-9]{20}", run) and path.name == run + ".verified.json":
            result["iterations"][run] = iteration["settings"]
    # Run IDs end in a fixed-width UTC submission timestamp. A new comparison
    # of an older classifier must never change the default training iteration.
    requested = data.get("run")
    if requested == "latest":
        requested = max(result["iterations"], default="cp13-round4-large-002")
        result["resolvedRun"] = requested
    for run in [*RUNS, *result["iterations"]]:
        saved = comparison(directory, config, labels, run, requested == run, write, groups)
        if saved:
            result["models"].append(dict(saved, variant=run, training=training_info(saved)))
    n = sample.get("benchmark")
    if n:
        if primary[:n] != list(range(n)):
            raise ValueError("Fixed validation benchmark is incomplete.")
        fixed = dict(list(labels.items())[:n])
        result["progression"] = []
        for run in sorted(result["iterations"]):
            saved = comparison(directory, config, fixed, run, requested == run, write, groups[:n])
            if saved:
                interval = stream_interval(fixed.values(), saved["model"], [rows[i]["video"] for i in primary[:n]])
                result["progression"].append(dict(run=run, scores=saved["machine"], interval=interval))
    result["models"].sort(key=lambda model: model["created"], reverse=True)
    return result

# The two original snapshots predate training metadata in CT responses.
# Verified against CT 106 metrics.json and the manifest checksums.
def training_info(saved):
    if saved.get("training"):
        return saved["training"]
    if saved.get("manifest") in {
        "58cb18bf7d2f92d8397179fd72448403e686ef6e3e9215d0bffb179573a0eaf6",
        "068a8b31e7eca61a5e657855ddaa202bb440e4fae85d7eff396b876b7e29b76c",
    }:
        return dict(rows=14519, streams=12, context="prior4")
    return {}
