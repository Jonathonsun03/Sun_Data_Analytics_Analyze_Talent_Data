"""Fit and compare a matched CP13 intervention on the 12-stream baseline."""

import json
from pathlib import Path

from py_scripts.lib.model_training.agreement_audit import ROW_KEY, kappa_at_all_cutoffs, saved_manifest
from py_scripts.lib.model_training.modernbert import fit_modernbert, load_modernbert, predict_probabilities
from py_scripts.lib.model_training.nlp_artifacts import (
    checkpoint_files, experiment_paths, file_checksum, new_experiment, run_manifest,
    verify_experiment_storage,
)
from py_scripts.lib.model_training.nlp_remote import require_nlp_worker, reserve_nlp_machine
from py_scripts.lib.model_training.study import new_directory, write_json
from py_scripts.lib.model_training.targeted_examples import BASELINE_RUN, TARGET_WEIGHT, read_examples
from py_scripts.lib.model_training.training import load_examples
from py_scripts.lib.model_training.troubleshooting import metrics
from py_scripts.lib.model_training.troubleshooting_fit import training_streams


def matched_training_rows(rows, seed, settings):
    train, videos = training_streams(rows.loc[rows["split"].eq("train")], 4, seed)
    if len(videos) != 12 or videos != sorted(settings["selection"]["training_videos"]):
        raise ValueError("The reconstructed split differs from the 12-stream baseline manifest")
    if settings["selection"]["changed_labels"] != 0:
        raise ValueError("The 12-stream baseline must use the frozen archived labels")
    return train, videos


def split_metrics(scored):
    return {
        "overall": metrics(scored["archived_label"], scored["model_label"]),
        "by_talent": {
            talent: metrics(group["archived_label"], group["model_label"])
            for talent, group in scored.groupby("talent_code")
        },
    }


def score_rows(rows, scores, cutoff):
    scored = rows[ROW_KEY].assign(probability=scores)
    if not scored["probability"].between(0, 1).all():
        raise ValueError("Expected finite model probabilities from zero to one")
    return scored.assign(model_label=scored["probability"].ge(cutoff).astype(int))


def fit_targeted(study_dir, study_sha, run_id, example_set):
    require_nlp_worker()
    _, baseline, baseline_sha = saved_manifest(BASELINE_RUN, study_sha)
    settings = baseline["hyperparameters"]
    if baseline["backend"] != "modernbert" or settings["context"] != "prior4" or settings["batch_size"] != 1:
        raise ValueError("Expected the ModernBERT prior-four baseline at batch size 1")
    metadata, weights = experiment_paths(run_id)
    checkpoint_path = Path(baseline["base_checkpoint"]["path"])
    verify_experiment_storage(weights, checkpoint_path)
    checkpoint = checkpoint_files(checkpoint_path)
    if checkpoint["files"] != baseline["base_checkpoint"]["files"]:
        raise ValueError("The base checkpoint differs from the baseline snapshot")

    study = json.loads((study_dir / "study.json").read_text(encoding="utf-8"))
    rows = load_examples(study_dir)
    train, videos = matched_training_rows(rows, study["seed"], settings)
    validation = rows.loc[rows["split"].eq("validation")]
    selected, examples_sha = None, None
    if example_set is not None:
        selected, examples_sha = read_examples(study_dir, study_sha, example_set, train)
        train.loc[:, "training_weight"] = 1.0
        train.loc[train["item_id"].isin(selected["item_id"]), "training_weight"] = TARGET_WEIGHT

    with reserve_nlp_machine(), new_experiment(metadata, weights) as (staged, model_dir):
        scores, _ = fit_modernbert(
            train, validation, model_dir, checkpoint=checkpoint_path, seed=study["seed"],
            epochs=settings["epochs"], batch_size=settings["batch_size"], context=settings["context"],
        )
        sweep = kappa_at_all_cutoffs(validation["archived_label"], scores)
        cutoff = float(sweep.loc[sweep["kappa"].idxmax(), "cutoff"])
        scored = score_rows(validation, scores, cutoff)
        scored.to_csv(staged / "validation_predictions.csv", index=False)
        if selected is not None:
            selected.to_csv(staged / "weighted_items.csv", index=False)
        report = {
            "run_id": run_id, "experiment_type": "targeted_refit", "backend": "modernbert",
            "epochs": settings["epochs"], "batch_size": settings["batch_size"],
            "context": settings["context"], "threshold": cutoff,
            "selection": {
                "baseline_run": BASELINE_RUN, "baseline_manifest_sha256": baseline_sha,
                "training_videos": videos, "training_rows": len(train),
                "example_set": example_set, "examples_sha256": examples_sha,
                "weighted_rows": 0 if selected is None else len(selected),
                "target_weight": 1.0 if selected is None else TARGET_WEIGHT,
            },
            "validation": split_metrics(scored),
        }
        write_json(staged / "metrics.json", report)
        write_json(staged / "manifest.json", run_manifest(
            study_dir, study, metadata, weights, model_dir, checkpoint, report,
        ))
    return report


def matched_holdout_models(study_sha, control_run, weighted_run):
    models = []
    for run_id in (control_run, weighted_run):
        _, manifest, checksum = saved_manifest(run_id, study_sha)
        if manifest["experiment_type"] != "targeted_refit":
            raise ValueError(f"Expected a Round 3 fit for {run_id}")
        _, weights = experiment_paths(run_id)
        verify_experiment_storage(weights, None)
        model_dir = weights / "model"
        expected = manifest["artifacts"]["model_sha256"]
        actual = {path.name: file_checksum(path) for path in model_dir.iterdir() if path.is_file()}
        if not expected or actual != expected:
            raise ValueError(f"Saved model checksum mismatch for {run_id}")
        models.append((manifest, model_dir, checksum))
    control, weighted = (model[0] for model in models)
    left, right = (model["hyperparameters"] for model in (control, weighted))
    if left["selection"]["example_set"] is not None or right["selection"]["example_set"] is None:
        raise ValueError("Provide the unweighted control first and the weighted fit second")
    fields = ("baseline_manifest_sha256", "training_videos", "training_rows")
    if (
        any(left["selection"][key] != right["selection"][key] for key in fields)
        or any(left[key] != right[key] for key in left.keys() - {"selection", "threshold"})
        or any(control[key] != weighted[key] for key in ("base_checkpoint", "dependencies", "source_sha256"))
    ):
        raise ValueError("Round 3 fits do not share the same training settings and implementation")
    return models


def evaluate_holdout(study_dir, study_sha, run_id, control_run, weighted_run):
    require_nlp_worker()
    models = matched_holdout_models(study_sha, control_run, weighted_run)
    metadata, _ = experiment_paths(run_id, require_cache=False)
    rows = load_examples(study_dir)
    test = rows.loc[rows["split"].eq("test")]
    report = {}
    with reserve_nlp_machine(), new_directory(metadata, require_raw_root=False) as staged:
        for role, (manifest, model_dir, checksum) in zip(("control", "weighted"), models):
            settings = manifest["hyperparameters"]
            model, tokenizer, device, torch = load_modernbert(model_dir)
            scores = predict_probabilities(
                model, tokenizer, test, settings["batch_size"], device, torch, settings["context"],
            )
            del model, tokenizer
            cutoff = settings["threshold"]
            scored = score_rows(test, scores, cutoff)
            scored.to_csv(staged / f"{role}_test_predictions.csv", index=False)
            report[role] = {
                "run_id": manifest["run_id"], "manifest_sha256": checksum,
                "cutoff": cutoff, **split_metrics(scored),
            }
        write_json(staged / "metrics.json", report)
        write_json(staged / "manifest.json", {
            "run_id": run_id, "experiment_type": "targeted_holdout",
            "study": {"sha256": study_sha, "id": study_dir.name},
            "execution": models[0][0]["execution"],
            "source_runs": {role: result["manifest_sha256"] for role, result in report.items()},
        })
    return report
