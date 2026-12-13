"""Fit CP13 troubleshooting variants against the frozen validation set."""

import json
import random

from py_scripts.lib.model_training.agreement import threshold_for_kappa
from py_scripts.lib.model_training.modernbert import fit_modernbert
from py_scripts.lib.model_training.nlp_artifacts import (
    checkpoint_files, file_checksum, new_experiment, run_manifest, verify_experiment_storage,
)
from py_scripts.lib.model_training.nlp_remote import require_nlp_worker, reserve_nlp_machine
from py_scripts.lib.model_training.study import write_json
from py_scripts.lib.model_training.training import load_examples
from py_scripts.lib.model_training.troubleshooting import matched_recall, metrics
from py_scripts.lib.model_training.troubleshooting_review import read_review


def training_streams(train, count, seed):
    rng = random.Random(seed)
    selected = set()
    for talent, group in train.groupby("talent_code", sort=True):
        videos = sorted(group["video_id"].unique())
        if count is not None and not 1 <= count <= len(videos):
            raise ValueError(f"Choose 1–{len(videos)} training streams per talent for {talent}")
        rng.shuffle(videos)
        selected.update(videos[:count])
    return train.loc[train["video_id"].isin(selected)].copy(), sorted(selected)


def reviewed_training_labels(train, audit_dir):
    reviewed = read_review(audit_dir, "train").set_index("item_id")
    original = train.set_index("item_id")["archived_label"]
    found = original.reindex(reviewed.index)
    if found.isna().any() or not found.eq(reviewed["archived_label"]).all():
        raise ValueError("Reviewed training IDs or archived labels differ from the frozen study")
    corrected = train["item_id"].map(reviewed["human_cp13"])
    changed = int((corrected.notna() & corrected.ne(train["archived_label"])).sum())
    train["archived_label"] = corrected.fillna(train["archived_label"]).astype(int)
    return changed


def fit_diagnostic(study_dir, metadata, weights, args, audit_dir=None):
    require_nlp_worker()
    verify_experiment_storage(weights, args.checkpoint)
    study = json.loads((study_dir / "study.json").read_text(encoding="utf-8"))
    rows = load_examples(study_dir)
    train = rows.loc[rows["split"].eq("train")].copy()
    review_path = audit_dir / "train_completed.csv" if audit_dir is not None else None
    review_sha = file_checksum(review_path) if review_path is not None else None
    changed_labels = reviewed_training_labels(train, audit_dir) if audit_dir is not None else 0
    if review_path is not None and file_checksum(review_path) != review_sha:
        raise ValueError("The training review changed while it was being read")
    train, selected = training_streams(train, args.streams_per_talent, study["seed"])
    validation = rows.loc[rows["split"].eq("validation")].copy()
    if train["archived_label"].nunique() != 2 or validation["archived_label"].nunique() != 2:
        raise ValueError("Both training and validation must contain both archived classes")
    if not 0 < args.recall_floor <= 1:
        raise ValueError("Choose a recall floor in (0, 1]")
    with reserve_nlp_machine(), new_experiment(metadata, weights) as (staged, model_dir):
        checkpoint = checkpoint_files(args.checkpoint)
        scores, _ = fit_modernbert(
            train, validation, model_dir, checkpoint=args.checkpoint, seed=study["seed"],
            epochs=args.epochs, batch_size=args.batch_size, context=args.context,
            architecture=args.architecture,
        )
        validation["diagnostic_probability"] = scores
        cutoff = threshold_for_kappa(validation["archived_label"], scores)
        decisions = validation["diagnostic_probability"].ge(cutoff)
        validation[[
            "item_id", "video_id", "talent_code", "archived_label", "diagnostic_probability",
        ]].to_csv(staged / "validation_predictions.csv", index=False)
        report = {
            "experiment_type": "validation_diagnostic", "backend": args.architecture,
            "epochs": args.epochs, "batch_size": args.batch_size, "context": args.context,
            "threshold": cutoff, "selection": {
                "training_videos": selected, "changed_labels": changed_labels,
                "training_review_id": args.training_review_id,
                "training_review_sha256": review_sha,
            },
            "training_streams": len(selected), "training_rows": len(train),
            "training_positives": int(train["archived_label"].sum()),
            "validation": metrics(validation["archived_label"], decisions),
            "matched_recall": matched_recall(validation, "diagnostic", args.recall_floor),
        }
        write_json(staged / "metrics.json", report)
        write_json(staged / "manifest.json", run_manifest(
            study_dir, study, metadata, weights, model_dir, checkpoint, report,
        ))
    return {"run_id": args.model_run, **report}
