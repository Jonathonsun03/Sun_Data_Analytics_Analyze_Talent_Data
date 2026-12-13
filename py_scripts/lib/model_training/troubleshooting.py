"""Evaluate saved CP13 runs at matched recall on the frozen validation streams."""

import json
import subprocess
from pathlib import Path

import numpy as np
import pandas as pd
from sklearn.metrics import average_precision_score, precision_recall_curve

from py_scripts.lib.model_training.agreement import compare
from py_scripts.lib.model_training.modernbert import load_modernbert, predict_probabilities
from py_scripts.lib.model_training.nlp_artifacts import (
    experiment_paths, file_checksum, verify_experiment_storage,
)
from py_scripts.lib.model_training.nlp_remote import (
    CONTAINER, CONTAINER_ID, PVE_NODE, require_nlp_worker, reserve_nlp_machine,
)
from py_scripts.lib.model_training.study import new_directory, write_json
from py_scripts.lib.model_training.training import load_examples
from py_scripts.lib.model_training.troubleshooting_review import write_review_samples
from py_scripts.lib.utils.repo_paths import find_repo_root

SOURCE_RUNS = {
    "target-only": "modernbert-base-target-only-001",
    "prior4": "modernbert-base-prior4-001",
}


def metrics(reference, decisions):
    result = compare(reference, decisions)
    tp, fp, fn = (result[key] for key in ("tp", "fp", "fn"))
    return {
        **result,
        "precision": tp / (tp + fp) if tp + fp else None,
        "recall": tp / (tp + fn) if tp + fn else None,
        "f1": 2 * tp / (2 * tp + fp + fn) if tp + fp + fn else None,
    }


def matched_recall(rows, mode, recall_floor):
    probability = rows[f"{mode}_probability"]
    reference = rows["archived_label"]
    if reference.nunique() != 2:
        raise ValueError("Matched-recall evaluation requires both label classes")
    _, recall, thresholds = precision_recall_curve(reference, probability)
    # The highest threshold meeting the floor produces the fewest flags.
    cutoff = float(thresholds[np.flatnonzero(recall[:-1] >= recall_floor)[-1]])
    decisions = probability.ge(cutoff)
    report = {"threshold": cutoff, "overall": metrics(reference, decisions), "by_talent": {}}
    report["overall"]["average_precision"] = float(average_precision_score(reference, probability))
    for name, group in rows.groupby("talent_code"):
        group_reference = group["archived_label"]
        group_metrics = metrics(group_reference, decisions.loc[group.index])
        group_metrics["average_precision"] = (
            float(average_precision_score(group_reference, probability.loc[group.index]))
            if group_reference.nunique() == 2 else None
        )
        report["by_talent"][name] = group_metrics
    report["by_stream"] = [
        {
            "talent_code": talent, "video_id": video,
            **metrics(group["archived_label"], decisions.loc[group.index]),
        }
        for (talent, video), group in rows.groupby(["talent_code", "video_id"])
    ]
    return report


def load_source_run(mode, study_sha):
    metadata, weights = experiment_paths(SOURCE_RUNS[mode])
    manifest_path = metadata / "manifest.json"
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    if manifest["study"]["sha256"] != study_sha or manifest["hyperparameters"]["context"] != mode:
        raise ValueError(f"Study or context mismatch for {SOURCE_RUNS[mode]}")
    if manifest["backend"] != "modernbert":
        raise ValueError("Expected a saved ModernBERT experiment")
    model_dir = weights / "model"
    expected = manifest["artifacts"]["model_sha256"]
    actual = {p.name: file_checksum(p) for p in model_dir.iterdir() if p.is_file()}
    if not expected or actual != expected:
        raise ValueError(f"Saved model checksum mismatch for {SOURCE_RUNS[mode]}")
    return metadata, model_dir, manifest, file_checksum(manifest_path)


def attach_test_predictions(test, path, mode, cutoff):
    saved = pd.read_csv(path, dtype={"item_id": str})
    key = ["item_id", "archived_label", "talent_code"]
    if len(test) != len(saved):
        raise ValueError(f"Test row count differs for {mode}")
    aligned = test[key].merge(saved, on=key, validate="one_to_one")
    if len(test) != len(aligned) or not aligned["probability"].between(0, 1).all():
        raise ValueError(f"Test IDs, labels, or probabilities differ for {mode}")
    decisions = aligned["probability"].ge(cutoff)
    if not decisions.eq(aligned["model_label"]).all():
        raise ValueError(f"Saved decisions disagree with the manifest cutoff for {mode}")
    return test.merge(
        aligned[["item_id", "model_label"]].rename(columns={"model_label": f"{mode}_label"}),
        on="item_id", validate="one_to_one",
    )


def test_deltas(test):
    report = []
    for (talent, video), group in test.groupby(["talent_code", "video_id"], sort=True):
        summaries = [
            metrics(group["archived_label"], group[f"{mode}_label"]) for mode in SOURCE_RUNS
        ]
        report.append({
            "talent_code": talent, "video_id": video, "n": len(group),
            "archived_positives": summaries[0]["reference_positive"],
            "delta_fp": summaries[1]["fp"] - summaries[0]["fp"],
            "delta_fn": summaries[1]["fn"] - summaries[0]["fn"],
        })
    return report


def score_for_audit(rows, model_dir, mode, manifest):
    model, tokenizer, device, torch = load_modernbert(model_dir)
    probabilities = np.asarray(predict_probabilities(
        model, tokenizer, rows, manifest["hyperparameters"]["batch_size"], device, torch, mode,
    ))
    if not np.all((0 <= probabilities) & (probabilities <= 1)):
        raise ValueError(f"Invalid model probabilities for {mode}")
    return probabilities


def audit_runs(study_dir, study_sha, run_id, recall_floor):
    require_nlp_worker()
    if not 0 < recall_floor <= 1:
        raise ValueError("Choose a recall floor in (0, 1]")
    output, weights = experiment_paths(run_id)
    verify_experiment_storage(weights, None)
    rows = load_examples(study_dir)
    test = rows.loc[rows["split"].eq("test")].copy()
    diagnostic = rows.loc[rows["split"].isin(["train", "validation"])].copy()
    cutoffs, sources = {}, {}
    with reserve_nlp_machine(), new_directory(output, require_raw_root=False) as staged:
        for mode, source_run in SOURCE_RUNS.items():
            metadata, model_dir, manifest, checksum = load_source_run(mode, study_sha)
            cutoffs[mode] = manifest["hyperparameters"]["threshold"]
            diagnostic[f"{mode}_probability"] = score_for_audit(diagnostic, model_dir, mode, manifest)
            diagnostic[f"{mode}_label"] = diagnostic[f"{mode}_probability"].ge(cutoffs[mode]).astype(int)
            test = attach_test_predictions(test, metadata / "test_predictions.csv", mode, cutoffs[mode])
            sources[mode] = {"run_id": source_run, "manifest_sha256": checksum}
        validation = diagnostic.loc[diagnostic["split"].eq("validation")]
        validation[[
            "item_id", "video_id", "talent_code", "archived_label",
            "target-only_probability", "prior4_probability",
        ]].to_csv(staged / "validation_predictions.csv", index=False)
        study = json.loads((study_dir / "study.json").read_text(encoding="utf-8"))
        write_review_samples(
            staged, validation, diagnostic.loc[diagnostic["split"].eq("train")], cutoffs, study["seed"],
        )
        report = {
            "audit_directory": str(output), "study_sha256": study_sha,
            "source_runs": sources, "recall_floor": recall_floor,
            "validation": {mode: matched_recall(validation, mode, recall_floor) for mode in SOURCE_RUNS},
            "test_deltas_by_stream": test_deltas(test),
        }
        write_json(staged / "metrics.json", report)
        write_json(staged / "manifest.json", {
            "run_id": run_id,
            "study": {"id": study_dir.name, "sha256": study_sha},
            "execution": {"node": PVE_NODE, "container_id": CONTAINER_ID, "container": CONTAINER},
            "code_revision": subprocess.check_output(
                ["git", "-C", str(find_repo_root(Path(__file__))), "rev-parse", "HEAD"],
                text=True,
            ).strip(),
            "source_runs": sources,
        })
    return report
