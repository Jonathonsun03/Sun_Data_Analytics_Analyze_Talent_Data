"""Create an independent mixed queue from the first eight locked CP13 batches."""
import json
import uuid
from datetime import datetime, timezone
from pathlib import Path
from tempfile import TemporaryDirectory

from py_scripts.lib.model_training.studio_review import write, batch_edges, processed_root
from py_scripts.lib.model_training.studio_reports import selected_rows, locked_sample
from py_scripts.lib.model_training.studio_sample import sample, frozen_rubric
from py_scripts.lib.model_training.studio_reliability import schedule
from py_scripts.lib.model_training.studio_splits import queue_manifest
from py_scripts.lib.model_training.studio_training import frozen_inventory
from py_scripts.lib.talent_lifecycle.policy import require_allowed


def build(original):
    root = original.parent
    key = uuid.uuid5(uuid.NAMESPACE_URL, "continuous-v1/" + original.name).hex
    if (root/key).exists():
        return key
    state = json.loads((original/"review.json").read_text())
    config = state["config"]
    frozen, _, _, digest = frozen_inventory()
    if config["dataset"]["checksum"] != digest or config["rubric"] != frozen_rubric():
        raise ValueError("Original rubric or frozen dataset changed.")
    assert config["split"] == "validation" and config["size"] == 30
    for code, channel in state["channels"]:
        require_allowed(code, channel)
    manifest = json.loads((original/"sample.json").read_text())
    n = 240
    primary, _, _ = locked_sample(state, manifest)
    assert primary[:n] == list(range(n))
    prefix = list(selected_rows(original, manifest, range(n)).values())
    assert all(frozen[r["video"]] == "validation" for r in prefix)
    for row in prefix:
        row["role"] = "validation"
    seen = {r["id"] for r in prefix}
    assert len(seen) == n
    config.update(split="mixed", batches=110, repeat=10, name="CP13 · Continuous coding")
    config["dataset"]["name"] = "CP13 · Frozen streams"
    candidates, channels = sample(config)
    fresh = [r for r in candidates if r["id"] not in seen][:3000]
    assert len(fresh) == 3000 and {r["role"] for r in fresh} == {"train","validation"}
    if not all(r["role"] in ("train", "validation") and frozen[r["video"]] == r["role"] for r in fresh):
        raise ValueError("Invalid stream role.")
    items = prefix + fresh
    assert len({r["id"] for r in items}) == len(items)
    order = list(range(n)) + [n+i for i in schedule(len(fresh), 10, config["seed"])]
    edges = batch_edges(order, 30)
    config["batches"] = len(edges)
    queue = queue_manifest(config, items, order, edges)
    queue["benchmark"] = n
    answers = state["answers"][:n] + [None]*(len(order)-n)
    with TemporaryDirectory(dir=root.parent) as temp:
        dst = Path(temp)
        start = 0
        for i,end in enumerate(edges):
            write(dst/f"batch-{i}.json", [items[j] for j in order[start:end]])
            start = end
        write(dst/"sample.json", queue)
        for path in original.glob("cp13-studio-bert-*.verified.json"):
            write(dst/path.name, json.loads(path.read_text()))
        for path in original.glob("comparison-*.json"):
            model = json.loads(path.read_text())
            if model["machine"]["n"] == n:
                write(dst/path.name, model)
        write(dst/"review.json", dict(id=key, config=config, revision=0, locked=False,
              channels=channels, cursor=n, answers=answers, benchmark=n, origin=original.name,
              created=datetime.now(timezone.utc).isoformat()))
        dst.rename(root/key)
    return key


if __name__ == "__main__":
    print(build(processed_root()/"model_training/human_reviews/studio-v1/9a9cec60d29a5c8fa9ed15e5dea1d160"))
