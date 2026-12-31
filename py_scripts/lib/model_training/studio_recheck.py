"""Create independent blind rechecks from finalized first-pass labels."""

import json
import random
import secrets
import uuid
from datetime import datetime, timezone

from py_scripts.lib.model_training.studio_reliability import agreement
from py_scripts.lib.model_training.studio_reports import locked_sample, selected_rows


def create_recheck(directory, state, manifest, count, write):
    primary, _, _ = locked_sample(state, manifest)
    if state.get("parent") or type(count) is not int or not 1 <= count <= len(primary):
        raise ValueError("Choose an available number of locked first decisions.")
    seed = secrets.randbits(32)
    positions = random.Random(seed).sample(primary, count)
    source = selected_rows(directory, manifest, positions)
    config = dict(state["config"], name=state["config"]["name"]+" · Blind recheck",
                  repeat=0, seed=seed, balanced=False, size=30, batches=(count+29)//30)
    child = directory.parent / uuid.uuid4().hex
    child.mkdir(mode=0o700)
    edges = []
    for batch, start in enumerate(range(0, count, 30)):
        page = [source[i] for i in positions[start:start+30]]
        write(child / f"batch-{batch}.json", page)
        edges.append(start+len(page))
    reference = [dict(position=i, value=state["answers"][i]["value"],
                      saved=state["answers"][i].get("saved")) for i in positions]
    write(child / "sample.json", dict(order=list(range(count)), edges=edges, reference=reference))
    write(child / "review.json", dict(id=child.name, parent=state["id"], config=config,
          channels=state["channels"], revision=0, created=datetime.now(timezone.utc).isoformat(),
          locked=False, answers=[None]*count, cursor=0))
    return child


def recheck_result(manifest, answers):
    reference = manifest["reference"]
    keys = list(range(len(answers)))
    result = agreement(keys + keys, reference + answers)
    result["original"] = [item["value"] for item in reference]
    result["differences"] = [[i,i] for i, item in enumerate(reference)
                             if item["value"] != answers[i]["value"]]
    return result
