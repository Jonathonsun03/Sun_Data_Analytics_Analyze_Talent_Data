"""Reconstruct prior conversation from the original same-stream coding requests."""

import json

from py_scripts.lib.model_training.source import require_study_allowed
from py_scripts.lib.utils.paths import qualitative_batch_runs_root

STREAMERS = {"AVA1": "Avaritia Hawthorne", "KAT2": "Katya Sable", "LEI3": "Leia Memoria"}
WINDOWS = (4, 8, 12, 20)


def archived_rows(runs, videos):
    history = {}
    for run in runs:
        require_study_allowed()
        with (qualitative_batch_runs_root() / run / "batch_input.jsonl").open() as requests:
            for line in requests:
                payload = json.loads(json.loads(line)["body"]["input"][1]["content"])
                for target in payload["target_rows"]:
                    part = target["current_row"]
                    video = part["row_id"].rsplit("_", 1)[0]
                    if video not in videos:
                        continue
                    for item in [*target["previous_context_rows"], part]:
                        if item["row_id"].rsplit("_", 1)[0] != video:
                            raise ValueError("Context crosses stream boundary")
                        key = video, item["row_number"]
                        if history.setdefault(key, item) != item:
                            raise ValueError("Conflicting archived transcript rows")
    return history


def display_fields(part):
    return {key: part[key] for key in ("source", "speaker", "timecode", "text")}


def review_item(row, history):
    video, number = row["video_id"], row["line_number"]
    prior = [history[video, i] for i in range(max(1, number - max(WINDOWS)), number)]
    if history[video, number] != row["target"] or prior[-4:] != row["context"]:
        raise ValueError("Archived conversation differs from the frozen study")
    return {
        "streamer": STREAMERS.get(row.get("talent_code")),
        "id": row["item_id"], **display_fields(row["target"]),
        "context": [display_fields(part) for part in prior],
    }
