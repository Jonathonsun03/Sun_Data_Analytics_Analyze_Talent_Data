"""Copy the local CP13 desk into Studio once, retaining the original queue."""

import json
import uuid
from datetime import datetime, timezone
from pathlib import Path
from tempfile import TemporaryDirectory

from py_scripts.lib.model_training.review_batches import Reviews
from py_scripts.lib.model_training.source import TALENTS, require_study_allowed
from py_scripts.lib.model_training.studio_review import write
from py_scripts.lib.model_training.studio_sample import frozen_path, frozen_rubric


def snapshot(directory, desk, key):
    with (frozen_path() / "private/examples.jsonl").open() as handle:
        lineage = {r["item_id"]: (r["video_id"], r["talent_code"])
                   for r in map(json.loads, handle) if r["split"] == "validation"}
    answers, edges, originals = [], [], {}
    seen = set()
    for batch in range(1, len(desk.samples) + 1):
        path, rows, state = desk.read(batch)
        if path.exists():
            originals[path.name] = state
        if set(state["answers"]) - set(state["ids"]):
            raise ValueError("Unexpected answer in original batch")
        for row in rows:
            item = row["id"]
            if item in seen:
                raise ValueError("Duplicate validation message")
            seen.add(item)
            row["video"], row["talent"] = lineage[item]
            answer = state["answers"].get(item)
            if state["locked"]:
                if not answer or answer["value"] not in ("0", "1"):
                    raise ValueError("Incomplete locked batch")
                answer = dict(answer, locked=True)
            answers.append(answer)
        edges.append(len(answers))
        write(directory / f"batch-{batch-1}.json", rows)
    if seen != lineage.keys() or not originals:
        raise ValueError("Missing source progress or validation messages")
    write(directory / "sample.json", dict(order=list(range(len(answers))), edges=edges))
    write(directory / "original.json", originals)
    cursor = next((i for i, a in enumerate(answers) if not a or a["value"] == "?"), 0)
    dataset = dict(name="CP13 · Original review", source="cp13", study=frozen_path().name,
                   checksum=desk.digest, reviewer=desk.reviewer, sampling="balanced-v1")
    config = dict(name="CP13 · Crowd Participation · Original review", dataset=dataset,
                  size=30, batches=len(edges), window=8, seed=13, repeat=0, balanced=True,
                  split="validation", rubric=frozen_rubric())
    write(directory / "review.json", dict(id=key, config=config, channels=[[t, None] for t in TALENTS],
          revision=0, created=datetime.now(timezone.utc).isoformat(), locked=False,
          answers=answers, cursor=cursor))
    if originals != {p.name: json.loads(p.read_text()) for p in desk.root.glob("*.json")}:
        raise ValueError("Original progress changed during import. Retry.")


def import_local():
    desk = Reviews("local")
    key = uuid.uuid5(uuid.NAMESPACE_URL, f"cp13-v1/{desk.digest}/balanced-v1/local").hex
    root = frozen_path().parent / "human_reviews" / "studio-v1"
    destination = root / key
    if not destination.exists():
        root.mkdir(parents=True, exist_ok=True)
        with TemporaryDirectory(dir=root.parent) as temp:
            snapshot(Path(temp), desk, key)
            require_study_allowed()
            Path(temp).rename(destination)
    state = json.loads((destination / "review.json").read_text())
    return dict(id=key, cursor=state["cursor"], saved=sum(map(bool, state["answers"])))
