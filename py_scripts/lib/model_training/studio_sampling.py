"""Freeze a reproducible CP13 subset without changing a stream's assigned role."""

import hashlib
import json
from collections import Counter

from py_scripts.lib.model_training.studio_sample import frozen_path
from py_scripts.lib.model_training.studio_splits import SPLITS


def validate_plan(plan, groups, protected):
    if not isinstance(plan, dict) or set(plan) != {*SPLITS, "yes", "no"}:
        raise ValueError("Invalid sampling plan.")
    for role in SPLITS:
        videos = plan[role]
        if (not isinstance(videos, list) or not videos or
                any(not isinstance(v, str) or groups.get(v) != role for v in videos)
                or len(set(videos)) != len(videos)):
            raise ValueError("Choose distinct streams within each original group.")
    if protected.intersection(plan["train"]):
        raise ValueError("Exclude protected training streams.")
    if any(type(plan[k]) is not int or plan[k] < 1 for k in ("yes", "no")):
        raise ValueError("Choose at least one training message with and without the code.")


def select_labels(rows, settings, groups, protected, human):
    plan = settings["sample"]
    validate_plan(plan, groups, protected)
    pools = {0: {}, 1: {}}
    validation = Counter()
    for row in rows:
        video = row["video_id"]
        if row["split"] == "validation" and video in plan["validation"]:
            validation[row["archived_label"]] += 1
        if row["split"] != "train" or video not in plan["train"]:
            continue
        key = row["item_id"]
        if settings["source"] == "human" and key not in human:
            continue
        label = human[key] if settings["source"] == "human" else row["archived_label"]
        if key in pools[0] or key in pools[1]:
            raise ValueError("Duplicate training message.")
        pools[label][key] = label
    if not validation[0] or not validation[1]:
        raise ValueError("Include validation streams with both archived classes.")
    selected = {}
    for label, name in enumerate(("no", "yes")):
        count = plan[name]
        if count > len(pools[label]):
            raise ValueError("Too few eligible messages. Refresh training data and check your counts.")
        def rank(key):
            return hashlib.sha256(f"{settings['seed']}:{key}".encode()).digest()
        selected.update({key: label for key in sorted(pools[label], key=rank)[:count]})
    return selected


def freeze_sample(settings, groups, protected, human):
    with (frozen_path() / "private/examples.jsonl").open() as rows:
        return select_labels(map(json.loads, rows), settings, groups, protected, human)
