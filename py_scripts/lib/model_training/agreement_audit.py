"""Compare saved CP13 validation scores and sample disagreements for inspection."""

import json

import numpy as np
import pandas as pd

from py_scripts.lib.model_training.nlp_artifacts import experiment_paths, file_checksum
from py_scripts.lib.model_training.training import load_examples
from py_scripts.lib.model_training.troubleshooting import SOURCE_RUNS, metrics

ROW_KEY = ["item_id", "video_id", "talent_code", "archived_label"]
DIAGNOSTIC_RUNS = (
    "cp13-troubleshooting-001-streams-4",
    "cp13-troubleshooting-001-streams-6",
)


def kappa_at_all_cutoffs(labels, probabilities):
    """Evaluate every distinct validation decision set, highest cutoff first."""
    labels, probabilities = np.asarray(labels), np.asarray(probabilities, dtype=float)
    if labels.ndim != 1 or labels.shape != probabilities.shape or set(labels) != {0, 1}:
        raise ValueError("Expected paired scores and both archived label classes")
    if not np.all((0 <= probabilities) & (probabilities <= 1)):
        raise ValueError("Expected finite probabilities between zero and one")

    order = np.argsort(-probabilities)
    scores, labels = probabilities[order], labels[order].astype(np.int64)
    # Tied probabilities cross together. Count decisions at the end of each tie group.
    group_end = np.r_[np.flatnonzero(scores[:-1] != scores[1:]), len(scores) - 1]
    flagged = np.r_[0, group_end + 1]
    true_positive = np.r_[0, labels.cumsum()[group_end]]
    cutoffs = np.r_[np.nextafter(scores[0], np.inf), scores[group_end]]

    n, positives = len(labels), int(labels.sum())
    correct = n - positives - flagged + 2 * true_positive
    expected = positives * flagged + (n - positives) * (n - flagged)
    kappa = (correct * n - expected) / (n * n - expected)
    return pd.DataFrame({"cutoff": cutoffs, "flagged": flagged, "kappa": kappa})


def saved_manifest(run_id, study_sha):
    metadata, _ = experiment_paths(run_id, require_cache=False)
    path = metadata / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    if manifest["run_id"] != run_id or manifest["study"]["sha256"] != study_sha:
        raise ValueError(f"Run or frozen study mismatch for {run_id}")
    return metadata, manifest, file_checksum(path)


def align_scores(validation, path, probability_columns):
    saved = pd.read_csv(
        path, usecols=[*ROW_KEY, *probability_columns], float_precision="round_trip",
        dtype={column: str for column in ROW_KEY[:-1]},
    )
    aligned = validation[ROW_KEY].merge(saved, on=ROW_KEY, validate="one_to_one")
    if len(aligned) != len(validation) or len(aligned) != len(saved):
        raise ValueError(f"Saved predictions do not match the frozen validation rows: {path}")
    if not aligned[list(probability_columns)].apply(lambda col: col.between(0, 1)).all().all():
        raise ValueError(f"Invalid saved validation probabilities: {path}")
    return aligned.rename(columns=probability_columns)


def saved_validation_scores(validation, study_sha, audit_run):
    audit_dir, audit_manifest, _ = saved_manifest(audit_run, study_sha)
    rows = align_scores(validation, audit_dir / "validation_predictions.csv", {
        f"{mode}_probability": run_id for mode, run_id in SOURCE_RUNS.items()
    })
    settings = {}
    for mode, run_id in SOURCE_RUNS.items():
        _, manifest, checksum = saved_manifest(run_id, study_sha)
        if audit_manifest["source_runs"][mode] != {"run_id": run_id, "manifest_sha256": checksum}:
            raise ValueError(f"Validation scores were generated from a different {mode} model")
        settings[run_id] = manifest["hyperparameters"]

    for run_id in DIAGNOSTIC_RUNS:
        metadata, manifest, _ = saved_manifest(run_id, study_sha)
        scores = align_scores(validation, metadata / "validation_predictions.csv", {
            "diagnostic_probability": run_id,
        })
        rows = rows.merge(scores, on=ROW_KEY, validate="one_to_one")
        settings[run_id] = manifest["hyperparameters"]
    return rows, settings


def sample_disagreements(rows, run_id, cutoff, random_per_group=None):
    scored = rows[ROW_KEY].assign(probability=rows[run_id])
    scored["model_label"] = scored["probability"].ge(cutoff).astype(int)
    errors = scored.loc[scored["model_label"].ne(scored["archived_label"])].copy()
    errors["error"] = errors["model_label"].map({0: "Missed positive", 1: "False positive"})
    errors["distance"] = (errors["probability"] - cutoff).abs()

    groups = ["talent_code", "error"]
    if random_per_group is not None:
        if random_per_group < 1:
            raise ValueError("Choose a positive random sample size per group")
        shuffled = errors.sort_values("item_id").sample(frac=1, random_state=13)
        return shuffled.groupby(groups).head(random_per_group).assign(sample="Random within error group")

    # Sample across talents and both error types, then look near and far from the cutoff.
    ordered = errors.sort_values(["distance", "item_id"])
    near = ordered.groupby(groups).head(2).assign(sample="Near cutoff")
    remaining = ordered.loc[~ordered["item_id"].isin(near["item_id"])]
    far = remaining.groupby(groups).tail(2).assign(sample="Far from cutoff")
    return pd.concat([near, far]).sort_values([*groups, "sample", "distance", "item_id"])


def agreement_audit(study_dir, study_sha, audit_run, inspect_run=None, random_per_group=None):
    rows = load_examples(study_dir)
    validation = rows.loc[rows["split"].eq("validation")]
    scores, settings = saved_validation_scores(validation, study_sha, audit_run)
    comparisons = []
    for run_id, parameters in settings.items():
        probability, reference = scores[run_id], scores["archived_label"]
        sweep = kappa_at_all_cutoffs(reference, probability)
        cutoff = float(sweep.loc[sweep["kappa"].idxmax(), "cutoff"])
        saved_cutoff = parameters["threshold"]
        saved_metrics = metrics(reference, probability.ge(saved_cutoff))
        comparisons.append({
            "run_id": run_id, "context": parameters["context"], "cutoff": cutoff,
            **metrics(reference, probability.ge(cutoff)),
            "saved_cutoff": saved_cutoff, "saved_kappa": saved_metrics["kappa"],
        })
    comparisons.sort(key=lambda result: (-result["kappa"], result["run_id"]))
    selected = next((row for row in comparisons if row["run_id"] == inspect_run), None)
    if inspect_run is not None and selected is None:
        raise ValueError(f"Choose an inspection run from {', '.join(settings)}")
    selected = selected or comparisons[0]
    run_id, cutoff = selected["run_id"], selected["cutoff"]
    by_stream = [
        {
            "talent_code": talent, "video_id": video,
            **metrics(group["archived_label"], group[run_id].ge(cutoff)),
        }
        for (talent, video), group in scores.groupby(["talent_code", "video_id"])
    ]
    return {
        "study_sha256": study_sha, "audit_run": audit_run, "comparison": comparisons,
        "inspected_run": run_id, "by_stream": by_stream,
        "sample": sample_disagreements(scores, run_id, cutoff, random_per_group).to_dict("records"),
    }
