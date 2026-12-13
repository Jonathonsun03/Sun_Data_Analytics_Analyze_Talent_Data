"""Freeze analyst-selected CP13 contrast examples for a matched refit."""

import hashlib
import json

import pandas as pd

from py_scripts.lib.model_training.example_config import load_example_config as load_example_config
from py_scripts.lib.model_training.nlp_artifacts import validate_run_id
from py_scripts.lib.model_training.study import new_directory, write_json

BASELINE_RUN = "cp13-troubleshooting-001-streams-4"
TARGET_WEIGHT = 2.0


def example_directory(study_dir, name):
    return study_dir.parent / f"{study_dir.name}-targeted-examples" / validate_run_id(name)


def validate_examples(train, examples):
    if not examples:
        raise ValueError("Select at least one contrast with both archived labels")
    selected = pd.DataFrame(examples, columns=["item_id", "archived_label", "boundary"])
    if selected["item_id"].isna().any() or not selected["item_id"].is_unique:
        raise ValueError("Provide a unique item ID for each contrast example")
    if not selected["archived_label"].isin([0, 1]).all():
        raise ValueError("Contrast labels must be 0 or 1")
    if not selected["boundary"].map(lambda value: isinstance(value, str) and bool(value.strip())).all():
        raise ValueError("Name the boundary each contrast example illustrates")
    labels = selected["item_id"].map(train.set_index("item_id")["archived_label"])
    if not labels.eq(selected["archived_label"]).all():
        raise ValueError("Each contrast must match its archived label in the selected training streams")
    if not selected.groupby("boundary")["archived_label"].nunique().eq(2).all():
        raise ValueError("Select both a positive and a negative for each boundary")
    return selected.sort_values(["boundary", "item_id"])


def freeze_examples(study_dir, study_sha, name, train, examples):
    selected = validate_examples(train, examples)
    destination = example_directory(study_dir, name)
    with new_directory(destination) as staged:
        write_json(staged / "examples.json", {
            "study_sha256": study_sha, "baseline_run": BASELINE_RUN,
            "examples": selected.to_dict("records"),
        })
    return destination / "examples.json"


def read_examples(study_dir, study_sha, name, train):
    content = (example_directory(study_dir, name) / "examples.json").read_bytes()
    plan = json.loads(content)
    if plan["study_sha256"] != study_sha or plan["baseline_run"] != BASELINE_RUN:
        raise ValueError("The contrast examples belong to another study or baseline")
    return validate_examples(train, plan["examples"]), hashlib.sha256(content).hexdigest()
