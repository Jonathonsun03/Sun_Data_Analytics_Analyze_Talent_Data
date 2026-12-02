"""Score paired binary decisions on a fixed sample."""

import csv
import math
from pathlib import Path

import pandas as pd
from sklearn.metrics import cohen_kappa_score, confusion_matrix


def compare(reference, decisions):
    reference, decisions = list(reference), list(decisions)
    if not reference or len(reference) != len(decisions):
        raise ValueError("Expected a nonempty pair of equally sized label lists")
    if not set(reference + decisions) <= {0, 1}:
        raise ValueError("Expected binary decisions encoded as 0 or 1")
    tn, fp, fn, tp = map(int, confusion_matrix(reference, decisions, labels=[0, 1]).ravel())
    # Kappa is undefined if both raters assign the same single class to every row.
    kappa = None if tn == len(reference) or tp == len(reference) else float(
        cohen_kappa_score(reference, decisions, labels=[0, 1])
    )
    return {
        "n": len(reference),
        "kappa": kappa,
        "observed_agreement": (tn + tp) / len(reference),
        "reference_positive": tp + fn,
        "comparison_positive": tp + fp,
        "tn": tn, "fp": fp, "fn": fn, "tp": tp,
    }


def by_talent(rows, reference, decisions):
    return {
        "overall": compare(rows[reference], rows[decisions]),
        "by_talent": {
            name: compare(group[reference], group[decisions])
            for name, group in rows.groupby("talent_code", sort=True)
        },
    }


def human_agreement(study_dir: Path, completed_csv: Path):
    """Join a completed blind CSV to the frozen human-sample answer key."""
    key = pd.read_csv(study_dir / "private" / "human_reference.csv", dtype={"item_id": str})
    completed = {}
    with completed_csv.open(encoding="utf-8-sig", newline="") as file:
        reader = csv.DictReader(file)
        if not {"item_id", "human_cp13"} <= set(reader.fieldnames or []):
            raise ValueError("Expected item_id and human_cp13 columns")
        for row in reader:
            item_id, label = row["item_id"], (row["human_cp13"] or "").strip()
            if not item_id or item_id in completed or label not in {"0", "1"}:
                raise ValueError(f"Expected one binary decision for item {item_id!r}")
            completed[item_id] = int(label)
    if set(completed) != set(key["item_id"]):
        raise ValueError("Completed file must contain exactly the frozen sample item IDs")
    key["human_label"] = key["item_id"].map(completed)
    return by_talent(key, "archived_label", "human_label")


def threshold_for_kappa(labels, probabilities):
    """Choose a cutoff on validation data with deterministic tie-breaking."""
    probabilities = list(probabilities)
    if not all(math.isfinite(p) and 0 <= p <= 1 for p in probabilities):
        raise ValueError("Predictions must be finite probabilities")
    thresholds = [i / 100 for i in range(5, 100)]
    return max(
        thresholds,
        key=lambda cutoff: (
            compare(labels, (int(p >= cutoff) for p in probabilities))["kappa"],
            -abs(cutoff - 0.5),
            -cutoff,
        ),
    )
