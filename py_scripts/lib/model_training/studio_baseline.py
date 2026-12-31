"""Fixed CP13 CPU validation experiment. Only the verified worker fits and scores."""

import hashlib
import inspect
import json
import subprocess

from py_scripts.lib.model_training.nlp_remote import study_fingerprint, worker_command
from py_scripts.lib.model_training.source import require_study_allowed
from py_scripts.lib.model_training.studio_sample import frozen_path, frozen_rubric

RUN_ID = "cp13-studio-tfidf-001"


def fit_validation(path, meta, weights, source_hash):
    import json
    from importlib.metadata import version

    import joblib
    import numpy as np

    from py_scripts.lib.model_training.agreement import compare, threshold_for_kappa
    from py_scripts.lib.model_training.nlp_artifacts import file_checksum, new_experiment, run_manifest
    from py_scripts.lib.model_training.nlp_remote import require_nlp_worker
    from py_scripts.lib.model_training.source import require_study_allowed
    from py_scripts.lib.model_training.study import write_json
    from py_scripts.lib.model_training.training import fit_baseline, load_examples

    require_nlp_worker()
    require_study_allowed()
    study = json.loads((path / "study.json").read_text())
    rows = load_examples(path)
    train = rows.loc[rows.split.eq("train")]
    valid = rows.loc[rows.split.eq("validation")]
    if (len(train), len(valid)) != (25063, 6939) or not rows.item_id.is_unique:
        raise ValueError("Unexpected frozen CP13 sample")
    if rows.groupby("video_id").split.nunique().max() != 1:
        raise ValueError("Stream overlap across splits")
    np.random.seed(study["seed"])
    with new_experiment(meta, weights) as (folder, model):
        scores, _ = fit_baseline(train, valid, model)
        require_study_allowed()
        restored = joblib.load(model / "model.joblib").predict_proba(valid)[:, 1]
        cutoff = threshold_for_kappa(valid.archived_label, scores)
        if not np.allclose(scores, restored, rtol=0, atol=1e-8) or not np.array_equal(scores >= cutoff, restored >= cutoff):
            raise RuntimeError("Reload verification failed")
        predictions = valid[["item_id", "video_id", "talent_code", "archived_label"]].copy()
        predictions["probability"] = restored
        predictions["model_label"] = (restored >= cutoff).astype(int)
        predictions.to_csv(folder / "validation_predictions.csv", index=False)
        metrics = dict(backend="tfidf_logistic_regression", experiment_type="studio_validation",
                       training_rows=len(train), training_streams=int(train.video_id.nunique()),
                       threshold=cutoff, context="prior4", epochs=None, batch_size=None,
                       selection=dict(rule="Archived validation kappa, 0.05 to 0.99 in steps of 0.01"),
                       reload_verified=True, max_reload_probability_delta=float(np.abs(scores-restored).max()),
                       validation=compare(valid.archived_label, predictions.model_label))
        manifest = run_manifest(path, study, meta, weights, model, None, metrics)
        manifest["source_sha256"]["studio_dispatch"] = source_hash
        manifest["dependencies"]["joblib"] = version("joblib")
        manifest["artifacts"]["validation_predictions"] = "validation_predictions.csv"
        manifest["artifacts"]["validation_sha256"] = file_checksum(folder / "validation_predictions.csv")
        write_json(folder / "metrics.json", metrics)
        write_json(folder / "manifest.json", manifest)
    return metrics


def worker():
    import json
    import os
    import sys
    from pathlib import Path

    sys.path.insert(0, sys.argv[1])
    for key in ("OMP_NUM_THREADS", "MKL_NUM_THREADS", "OPENBLAS_NUM_THREADS"):
        os.environ[key] = "1"
    os.nice(10)
    from py_scripts.lib.model_training.nlp_artifacts import experiment_paths, file_checksum, verify_experiment_storage
    from py_scripts.lib.model_training.nlp_remote import require_nlp_worker, reserve_nlp_machine, study_fingerprint
    from py_scripts.lib.model_training.source import require_study_allowed
    from py_scripts.lib.model_training.study import study_path
    from py_scripts.lib.utils.env import load_repo_env

    load_repo_env()
    require_nlp_worker()
    require_study_allowed()
    run, digest, source_hash = sys.argv[2:]
    path = study_path()
    if study_fingerprint(path) != digest:
        raise ValueError("Frozen CP13 data changed")
    meta, weights = experiment_paths(run)
    verify_experiment_storage(weights, None)
    if meta.exists() or weights.exists():
        manifest = json.loads((meta / "manifest.json").read_text())
        if (manifest["run_id"] != run or manifest["study"]["sha256"] != digest
                or manifest["artifacts"]["validation_sha256"] != file_checksum(meta / "validation_predictions.csv")
                or manifest["artifacts"]["model_sha256"]["model.joblib"] != file_checksum(weights / "model/model.joblib")):
            raise ValueError("Existing CT experiment does not match")
        metrics = json.loads((meta / "metrics.json").read_text())
    else:
        available = int(Path("/proc/meminfo").read_text().split("MemAvailable:")[1].split()[0])
        if available < 4 * 1024**2:
            raise RuntimeError("Low CPU memory on CT 106")
        with reserve_nlp_machine():
            metrics = fit_validation(path, meta, weights, source_hash)
    print(json.dumps(dict(run=run, metrics=metrics), allow_nan=False))


def validate_baseline(state, request):
    config = state["config"]
    dataset = config.get("dataset", {})
    if (state.get("parent") or config["split"] not in ("validation", "mixed") or dataset.get("source") != "cp13"
            or dataset.get("ids") or config["rubric"] != frozen_rubric()
            or request.get("confirm") != RUN_ID or request.get("revision") != state["revision"]):
        raise ValueError("Open the full frozen CP13 study with validation decisions and confirm the fixed CPU run.")
    return dataset


def run_baseline(state, request):
    dataset = validate_baseline(state, request)
    require_study_allowed()
    digest = study_fingerprint(frozen_path())
    if digest != dataset.get("checksum"):
        raise ValueError("Frozen CP13 study changed. Training cancelled.")
    source = inspect.getsource(fit_validation) + "\n" + inspect.getsource(worker) + "\nworker()"
    args = [RUN_ID, digest, hashlib.sha256(source.encode()).hexdigest()]
    try:
        result = subprocess.run(worker_command(args, verify_store=True, python_source=source),
                                capture_output=True, text=True, check=True, timeout=220)
        response = json.loads(result.stdout)
    except (OSError, subprocess.SubprocessError, ValueError) as exc:
        raise ValueError("CT 106 CPU run unconfirmed. Check worker availability and storage before retrying.") from exc
    if response.get("run") != RUN_ID or not response.get("metrics", {}).get("reload_verified"):
        raise ValueError("Worker did not confirm a verified baseline.")
    return response
