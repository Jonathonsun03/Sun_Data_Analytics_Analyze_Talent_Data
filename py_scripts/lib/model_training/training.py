"""Train a CP13 classifier and evaluate archived-label reproduction."""

import json
from pathlib import Path

import joblib
import numpy as np
import pandas as pd
from sklearn.compose import ColumnTransformer
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import LogisticRegression
from sklearn.pipeline import make_pipeline

from py_scripts.lib.model_training.agreement import by_talent, threshold_for_kappa
from py_scripts.lib.model_training.nlp_artifacts import (
    checkpoint_files, new_experiment, run_manifest, verify_experiment_storage,
)
from py_scripts.lib.model_training.nlp_remote import require_nlp_worker, reserve_nlp_machine
from py_scripts.lib.model_training.source import require_study_allowed
from py_scripts.lib.model_training.study import model_text, write_json


def load_examples(study_dir):
    rows = pd.read_json(
        study_dir / "private" / "examples.jsonl", lines=True,
        dtype={"item_id": str, "video_id": str, "talent_code": str},
    )
    text = pd.DataFrame(
        [model_text(row) for row in rows.itertuples(index=False)],
        columns=["target_text", "context_text"],
        index=rows.index,
    )
    return rows.join(text)


def baseline():
    return make_pipeline(
        ColumnTransformer([
            ("target_words", TfidfVectorizer(
                ngram_range=(1, 2), min_df=2, max_features=30_000
            ), "target_text"),
            ("target_chars", TfidfVectorizer(
                analyzer="char", ngram_range=(2, 5), min_df=3, max_features=40_000
            ), "target_text"),
            ("context_words", TfidfVectorizer(
                ngram_range=(1, 2), min_df=3, max_features=30_000
            ), "context_text"),
        ]),
        LogisticRegression(solver="liblinear", max_iter=1_000),
    )


def fit_baseline(train, validation, model_dir):
    require_nlp_worker()
    model = baseline()
    model.fit(train, train["archived_label"])
    joblib.dump(model, model_dir / "model.joblib")
    return model.predict_proba(validation)[:, 1], lambda rows: model.predict_proba(rows)[:, 1]


def training_agreement(test, cutoff, prediction, study_dir):
    predictions = test[["item_id", "talent_code", "archived_label"]].copy()
    predictions["probability"] = prediction
    if not predictions["probability"].between(0, 1).all():
        raise ValueError("Test predictions must be finite probabilities")
    predictions["model_label"] = (predictions["probability"] >= cutoff).astype(int)
    sample_ids = pd.read_csv(
        study_dir / "private" / "human_reference.csv", dtype={"item_id": str}
    )["item_id"]
    sample = predictions.loc[predictions["item_id"].isin(sample_ids)]
    if len(sample) != len(sample_ids):
        raise ValueError("Frozen coding sample does not match the model test split")
    return predictions, {
        "test": by_talent(predictions, "archived_label", "model_label"),
        "human_sample": by_talent(sample, "archived_label", "model_label"),
    }


def fit_model(train, validation, model_dir, *, checkpoint, seed, epochs, batch_size, tune, context):
    if tune:
        from py_scripts.lib.model_training.tuned_tfidf import fit_tuned_tfidf

        scores, predict, selection = fit_tuned_tfidf(train, validation, model_dir)
        return scores, predict, selection, "tuned_tfidf_logistic_regression"
    if checkpoint is None:
        scores, predict = fit_baseline(train, validation, model_dir)
        return scores, predict, None, "tfidf_logistic_regression"

    from py_scripts.lib.model_training.modernbert import fit_modernbert

    scores, predict = fit_modernbert(
        train, validation, model_dir, checkpoint=checkpoint, seed=seed,
        epochs=epochs, batch_size=batch_size, context=context,
    )
    return scores, predict, None, "modernbert"


def train_model(
    study_dir: Path, metadata_dir: Path, weights_dir: Path, *, checkpoint=None,
    epochs=1, batch_size=16, tune=False, context="prior4",
):
    require_nlp_worker()
    if context not in {"target-only", "prior4"}:
        raise ValueError("Use target-only or prior4 as the context mode")
    if checkpoint is not None and tune:
        raise ValueError("Use either ModernBERT or the TF-IDF validation search")
    if checkpoint is None and context != "prior4":
        raise ValueError("Use --context with a ModernBERT checkpoint")
    verify_experiment_storage(weights_dir, checkpoint)
    require_study_allowed()
    with reserve_nlp_machine():
        return _train_experiment(
            study_dir, metadata_dir, weights_dir, checkpoint=checkpoint,
            epochs=epochs, batch_size=batch_size, tune=tune, context=context,
        )


def _train_experiment(
    study_dir, metadata_dir, weights_dir, *, checkpoint, epochs, batch_size, tune, context,
):
    study = json.loads((study_dir / "study.json").read_text(encoding="utf-8"))
    rows = load_examples(study_dir)
    train, validation, test = (
        rows.loc[rows["split"] == split] for split in ("train", "validation", "test")
    )
    with new_experiment(metadata_dir, weights_dir) as (staged, model_dir):
        base_checkpoint = checkpoint_files(checkpoint)
        scores, predict, selection, backend = fit_model(
            train, validation, model_dir, checkpoint=checkpoint, seed=study["seed"],
            epochs=epochs, batch_size=batch_size, tune=tune, context=context,
        )
        cutoff = (
            selection["selected"]["cutoff"] if selection
            else threshold_for_kappa(validation["archived_label"], scores)
        )
        validation_result = validation.assign(model_label=(np.asarray(scores) >= cutoff).astype(int))
        require_study_allowed()
        predictions, metrics = training_agreement(test, cutoff, predict(test), study_dir)
        predictions.to_csv(staged / "test_predictions.csv", index=False)
        report = {
            "study_id": study_dir.name,
            "code_id": study["code_id"],
            "codebook_checksum": study["rubric"]["checksum"],
            "backend": backend,
            "checkpoint": str(checkpoint.resolve()) if checkpoint is not None else None,
            "epochs": epochs if checkpoint is not None else None,
            "batch_size": batch_size if checkpoint is not None else None,
            "context": context,
            "threshold": cutoff,
            "validation": by_talent(validation_result, "archived_label", "model_label"),
            "selection": selection,
            **metrics,
        }
        write_json(staged / "metrics.json", report)
        write_json(staged / "manifest.json", run_manifest(
            study_dir, study, metadata_dir, weights_dir, model_dir, base_checkpoint, report
        ))
    return report
