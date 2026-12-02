"""Exercise the CP13 ModernBERT train, save, and reload path on CT106."""

import json

import numpy as np
import pandas as pd

from py_scripts.lib.model_training.agreement import compare, threshold_for_kappa
from py_scripts.lib.model_training.modernbert import fit_modernbert, load_modernbert, predict_probabilities
from py_scripts.lib.model_training.nlp_artifacts import (
    checkpoint_files, new_experiment, run_manifest, verify_experiment_storage,
)
from py_scripts.lib.model_training.nlp_remote import require_nlp_worker, reserve_nlp_machine
from py_scripts.lib.model_training.source import require_study_allowed
from py_scripts.lib.model_training.study import write_json
from py_scripts.lib.model_training.training import load_examples

TRAIN_PER_LABEL = 8
VALIDATION_PER_LABEL = 4
CONTEXT = "prior4"


def small_test_examples(rows, split, per_label):
    # Include both extremes of length for each label without sampling the holdout.
    subset = rows.loc[rows["split"] == split]
    by_length = subset.assign(
        input_chars=subset["target_text"].str.len() + subset["context_text"].str.len()
    ).sort_values(["input_chars", "item_id"])
    examples = []
    for label in (0, 1):
        candidates = by_length.loc[by_length["archived_label"] == label]
        if len(candidates) < per_label:
            raise ValueError(f"Insufficient CP13 examples for label {label} in {split}")
        short = per_label // 2
        examples.extend([candidates.head(short), candidates.tail(per_label - short)])
    return pd.concat(examples)


def validate_reload(model_dir, validation, batch_size, before, cutoff):
    model, tokenizer, device, torch = load_modernbert(model_dir)
    scores = np.asarray(predict_probabilities(
        model, tokenizer, validation, batch_size, device, torch, CONTEXT,
    ))
    diff = float(np.max(np.abs(before - scores)))
    agrees = np.array_equal(before >= cutoff, scores >= cutoff)
    if not agrees or not np.allclose(before, scores, rtol=0, atol=1e-6):
        raise RuntimeError(f"Reloaded CP13 test model disagrees with its saved run (max delta {diff})")
    return diff


def run_small_training_test(study_dir, metadata_dir, weights_dir, *, checkpoint, batch_size):
    require_nlp_worker()
    verify_experiment_storage(weights_dir, checkpoint)
    require_study_allowed()
    if not 1 <= batch_size <= 2 * TRAIN_PER_LABEL:
        raise ValueError("Small training test batch size must be between 1 and 16")

    import torch

    if not torch.cuda.is_available():
        raise RuntimeError("The small training test requires CUDA inside CT106")
    study = json.loads((study_dir / "study.json").read_text(encoding="utf-8"))
    rows = load_examples(study_dir)
    train = small_test_examples(rows, "train", TRAIN_PER_LABEL)
    validation = small_test_examples(rows, "validation", VALIDATION_PER_LABEL)
    with reserve_nlp_machine(), new_experiment(metadata_dir, weights_dir) as (staged, model_dir):
        source = checkpoint_files(checkpoint)
        torch.cuda.reset_peak_memory_stats()
        scores, predict = fit_modernbert(
            train, validation, model_dir, checkpoint=checkpoint, seed=study["seed"],
            epochs=1, batch_size=batch_size, context=CONTEXT,
        )
        peak_memory = torch.cuda.max_memory_allocated()
        del predict
        before = np.asarray(scores)
        cutoff = threshold_for_kappa(validation["archived_label"], before)
        max_delta = validate_reload(model_dir, validation, batch_size, before, cutoff)
        report = {
            "experiment_type": "small_training_test",
            "study_id": study_dir.name,
            "backend": "modernbert",
            "epochs": 1,
            "batch_size": batch_size,
            "context": CONTEXT,
            "threshold": cutoff,
            "selection": None,
            "training_rows": len(train),
            "validation": compare(validation["archived_label"], before >= cutoff),
            "reload_verified": True,
            "max_reload_probability_delta": max_delta,
            "peak_training_cuda_allocated_bytes": peak_memory,
        }
        write_json(staged / "metrics.json", report)
        write_json(staged / "manifest.json", run_manifest(
            study_dir, study, metadata_dir, weights_dir, model_dir, source, report,
        ))
    return report
