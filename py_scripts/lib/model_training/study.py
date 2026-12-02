"""Freeze the video split, two evaluation samples, and their provenance."""

import json
import os
import random
import re
from contextlib import contextmanager
from pathlib import Path
from tempfile import TemporaryDirectory

import pandas as pd

from py_scripts.lib.model_training.source import (
    CODE, CODEBOOK, DATASET, RUNS, attach_archived_inputs, published_reference,
    require_study_allowed,
)
from py_scripts.lib.utils.paths import default_talent_root, processed_root

DEFAULT_STUDY = "cp13-v1"


def study_path(name=DEFAULT_STUDY):
    if not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9_.-]*", name):
        raise ValueError("Study ID must be a single directory name")
    return processed_root() / "model_training" / name


@contextmanager
def new_directory(path, *, require_raw_root=True):
    path = path.resolve()
    try:
        raw_root = default_talent_root()
    except SystemExit:
        if require_raw_root:
            raise
    else:
        if path.is_relative_to(raw_root.resolve()):
            raise ValueError("Study outputs belong outside the raw talent data tree")
    if path.exists():
        raise FileExistsError(f"{path} already exists. Choose a new study or model run path.")
    path.parent.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(prefix=".preparing-", dir=path.parent) as temp:
        staged = Path(temp) / "output"
        staged.mkdir(mode=0o700)
        yield staged
        require_study_allowed()
        # An existing completed destination is nonempty, so a competing rename fails.
        os.rename(staged, path)


def video_split(rows, seed):
    rng = random.Random(seed)
    mapping = []
    for talent, group in rows.groupby("talent_code", sort=True):
        videos = sorted(group["video_id"].unique())
        if len(videos) != 10:
            raise ValueError(f"Expected ten eligible videos for {talent}, found {len(videos)}")
        rng.shuffle(videos)
        mapping.extend(
            {"talent_code": talent, "video_id": video, "split": split}
            for video, split in zip(videos, ["train"] * 6 + ["validation"] * 2 + ["test"] * 2)
        )
    if len({row["video_id"] for row in mapping}) != len(mapping):
        raise ValueError("A video was assigned to more than one talent")
    return mapping


def model_text(row):
    """Keep the archived target and context distinct in every model input."""
    target = row.target["text"]
    context = "\n".join(f"{part['source']}: {part['text']}" for part in row.context)
    return target, context


def remove_cross_split_duplicates(rows):
    features = [model_text(row) for row in rows.itertuples(index=False)]
    candidate = rows.assign(input_key=features)
    test_keys = set(candidate.loc[candidate["split"] == "test", "input_key"])
    validation_keys = set(candidate.loc[candidate["split"] == "validation", "input_key"])
    remove = (
        candidate["split"].eq("validation") & candidate["input_key"].isin(test_keys)
        | candidate["split"].eq("train") & candidate["input_key"].isin(test_keys | validation_keys)
    )
    removed = candidate.loc[remove, "split"].value_counts().to_dict()
    return candidate.loc[~remove].drop(columns="input_key"), removed


def write_study_files(staged, rows, rubric, split, checks, seed, sample_per_talent):
    private = staged / "private"
    private.mkdir(mode=0o700)
    rows.to_json(private / "examples.jsonl", orient="records", lines=True, force_ascii=False)
    holdout = rows.loc[rows["split"] == "test"]
    rng = random.Random(seed)
    sampled = []
    for _, group in holdout.groupby("talent_code", sort=True):
        sampled.extend(rng.sample(list(group.index), min(sample_per_talent, len(group))))
    rng.shuffle(sampled)
    review = holdout.loc[sampled]
    review[["item_id", "talent_code", "archived_label"]].to_csv(
        private / "human_reference.csv", index=False
    )
    blind = pd.DataFrame(
        {
            "item_id": review["item_id"],
            "target": review["target"].map(lambda row: row["text"]),
            "prior_context": [
                model_text(row)[1] for row in review.itertuples(index=False)
            ],
            "human_cp13": "",
        }
    )
    blind.to_csv(staged / "blind_coding.csv", index=False)
    metadata = {
        "schema_version": 1,
        "dataset_id": DATASET,
        "codebook_id": CODEBOOK,
        "code_id": CODE,
        "rubric": rubric,
        "source_pipeline_runs": RUNS,
        "seed": seed,
        "video_split": split,
        **checks,
        "human_sample_size": len(review),
        "human_sample_per_talent_target": sample_per_talent,
        "counts": rows.groupby(["split", "talent_code"]).size().rename("n").reset_index()
        .to_dict(orient="records"),
    }
    write_json(staged / "study.json", metadata)
    return metadata


def write_json(path, value):
    path.write_text(json.dumps(value, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")


def prepare_study(path: Path, *, seed=13, sample_per_talent=100):
    if sample_per_talent < 1:
        raise ValueError("At least one review item per talent is required")
    with new_directory(path) as staged:
        rubric, reference = published_reference()
        split = video_split(reference, seed)
        rows, quote_differences = attach_archived_inputs(reference, rubric["definition"])
        rows = rows.merge(pd.DataFrame(split), on=["talent_code", "video_id"], validate="many_to_one")
        rows, removed = remove_cross_split_duplicates(rows)
        if any(rows.groupby("split")["archived_label"].nunique().reindex(
            ["train", "validation", "test"], fill_value=0
        ) != 2):
            raise ValueError("Each split must have both archived label classes")
        checks = {
            "removed_duplicate_inputs": removed,
            "archived_quote_escaping_differences": quote_differences,
        }
        return write_study_files(staged, rows, rubric, split, checks, seed, sample_per_talent)
