"""Select a text classifier for archived CP13 labels on validation streams."""

import joblib
import numpy as np
from sklearn.compose import ColumnTransformer
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import LogisticRegression
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import FunctionTransformer

from py_scripts.lib.model_training.agreement import compare, threshold_for_kappa
from py_scripts.lib.model_training.nlp_remote import require_nlp_worker
from py_scripts.lib.model_training.source import require_study_allowed

CONTEXT_WEIGHTS = (
    ("target_only", 0.0, 0.0),
    ("light_context", 0.25, 0.35),
    ("full_context", 0.7, 0.7),
)
REGULARIZATION = (0.3, 1.0, 3.0)


def make_features():
    word = {"ngram_range": (1, 2), "token_pattern": r"(?u)\b\w+\b", "sublinear_tf": True}
    return ColumnTransformer([
        ("target_words", TfidfVectorizer(**word, min_df=2, max_features=40_000), "target_text"),
        ("target_chars", TfidfVectorizer(
            analyzer="char", ngram_range=(2, 5), sublinear_tf=True,
            min_df=2, max_features=60_000,
        ), "target_text"),
        ("context", TfidfVectorizer(**word, min_df=3, max_features=25_000), "context_text"),
        ("last_turn", TfidfVectorizer(**word, min_df=3, max_features=20_000), "last_turn_text"),
    ])


def with_last_turn(rows):
    return rows.assign(
        last_turn_text=rows["context"].map(
            lambda parts: f"{parts[-1]['source']}: {parts[-1]['text']}" if parts else ""
        )
    )


def context_scaling(features, context, last_turn):
    scale = np.ones(features.output_indices_["last_turn"].stop)
    weights = {"context": context, "last_turn": last_turn}
    for key, weight in weights.items():
        scale[features.output_indices_[key]] = weight
    return scale, weights


def fit_tuned_tfidf(train, validation, model_dir):
    require_nlp_worker()
    train, validation = with_last_turn(train), with_last_turn(validation)
    features = make_features()
    train_matrix = features.fit_transform(train)
    validation_matrix = features.transform(validation)
    truth = validation["archived_label"]
    candidates = []
    best_kappa = -float("inf")
    for name, context, last_turn in CONTEXT_WEIGHTS:
        require_study_allowed()
        scale, weights = context_scaling(features, context, last_turn)
        train_scaled = train_matrix.multiply(scale).tocsr()
        validation_scaled = validation_matrix.multiply(scale).tocsr()
        train_scaled.eliminate_zeros()
        validation_scaled.eliminate_zeros()
        for c_value in REGULARIZATION:
            model = LogisticRegression(C=c_value, solver="liblinear", max_iter=1_000)
            model.fit(train_scaled, train["archived_label"])
            scores = model.predict_proba(validation_scaled)[:, 1]
            cutoff = threshold_for_kappa(truth, scores)
            kappa = compare(truth, (scores >= cutoff).astype(int))["kappa"]
            candidate = {
                "context_features": name, "C": c_value, "cutoff": cutoff,
                "validation_kappa": kappa, **weights,
            }
            candidates.append(candidate)
            if kappa > best_kappa:
                best_kappa = kappa
                best_model, best_scores, best_weights, winner = model, scores, weights, candidate

    features.set_params(transformer_weights=best_weights)
    model = make_pipeline(FunctionTransformer(with_last_turn), features, best_model)
    joblib.dump(model, model_dir / "model.joblib")
    return best_scores, lambda rows: model.predict_proba(rows)[:, 1], {
        "selected": winner, "candidates": candidates,
    }
