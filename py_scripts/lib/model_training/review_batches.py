"""Blind, disjoint validation samples and atomic reviewer progress."""

import json
import random
from collections import defaultdict
from itertools import zip_longest
from tempfile import NamedTemporaryFile

from py_scripts.lib.model_training.nlp_remote import study_fingerprint
from py_scripts.lib.model_training.review_context import WINDOWS, archived_rows, review_item
from py_scripts.lib.model_training.review_compare import compare_locked
from py_scripts.lib.model_training.source import require_study_allowed
from py_scripts.lib.model_training.study import study_path


def batches(study):
    groups = defaultdict(list)
    with (study / "private/examples.jsonl").open() as source:
        rows = [row for row in map(json.loads, source) if row["split"] == "validation"]
    history = archived_rows(
        sorted({row["pipeline_run_id"] for row in rows}), {row["video_id"] for row in rows}
    )
    for row in rows:
        groups[row["talent_code"]].append(review_item(row, history))
    rng = random.Random(13)
    for group in groups.values():
        rng.shuffle(group)
    ordered = [item for trio in zip_longest(*groups.values()) for item in trio if item]
    if not ordered or len({item["id"] for item in ordered}) != len(ordered):
        raise ValueError("Missing or duplicate validation IDs")
    result = [ordered[i:i + 30] for i in range(0, len(ordered), 30)]
    for batch in result:
        rng.shuffle(batch)
    return result


class Reviews:
    def __init__(self, reviewer):
        require_study_allowed()
        study = study_path()
        self.digest = study_fingerprint(study)
        self.rubric = json.loads((study / "study.json").read_text())["rubric"]
        self.samples = batches(study)
        self.root = study.parent / "human_reviews" / study.name / self.digest / "balanced-v1" / reviewer
        self.reviewer = reviewer

    def read(self, number):
        if type(number) is not int or not 1 <= number <= len(self.samples):
            raise ValueError("Unknown batch")
        path = self.root / f"{number}.json"
        rows = self.samples[number - 1]
        ids = [row["id"] for row in rows]
        state = {"ids": ids, "answers": {}, "revision": 0, "locked": False}
        if path.exists():
            state = json.loads(path.read_text())
            if state["ids"] != ids:
                raise ValueError("Sample changed")
        return path, rows, state

    def save(self, path, state):
        self.root.mkdir(parents=True, exist_ok=True)
        state["revision"] += 1
        with NamedTemporaryFile("w", dir=self.root, delete=False) as out:
            json.dump(state, out)
        path_tmp = path.parent / out.name
        path_tmp.replace(path)

    def process(self, data):
        require_study_allowed()
        number = data["batch"]
        path, rows, state = self.read(number)
        action = data.get("action")
        if action and state["revision"] != data["revision"]:
            raise ValueError("Progress changed. Refresh the page.")
        answers = state["answers"]
        if action == "save":
            key, value, note = data["id"], data["value"], data["note"]
            if state["locked"] or key not in state["ids"] or value not in ("0", "1", "?"):
                raise ValueError("Invalid or locked decision")
            if not isinstance(note, str) or len(note) > 2000:
                raise ValueError("Invalid note")
            window = data.get("window")
            if window not in WINDOWS:
                raise ValueError("Reload the desk to select a supported context window")
            item = rows[state["ids"].index(key)]
            answers[key] = {
                "value": value, "note": note, "window": window,
                "prior_rows": min(window, len(item["context"])), "speakers_shown": True,
            }
            self.save(path, state)
        elif action == "lock" and not state["locked"]:
            if any(answers.get(key, {}).get("value") not in ("0", "1") for key in state["ids"]):
                raise ValueError("Resolve all uncertain decisions first")
            state["locked"] = True
            self.save(path, state)
        elif action == "compare" and state["locked"] and "results" not in state:
            labels = {key: int(answers[key]["value"]) for key in state["ids"]}
            state["results"] = compare_locked(self.digest, labels)
            self.save(path, state)
        return dict(state, batch=number, rows=rows, total=len(self.samples),
                    reviewer=self.reviewer, rubric=self.rubric)
