#!/usr/bin/env python3
"""Prepare CP13 data and dispatch model runs to Proxmox NLP."""

import argparse
import json
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(REPO_ROOT))

from py_scripts.lib.model_training.agreement import human_agreement
from py_scripts.lib.model_training.nlp_artifacts import experiment_paths, validate_run_id
from py_scripts.lib.model_training.nlp_remote import (
    CONTAINER, CONTAINER_ID, PVE_NODE, require_nlp_worker, run_on_nlp, study_fingerprint,
)
from py_scripts.lib.model_training.source import require_study_allowed
from py_scripts.lib.model_training.study import DEFAULT_STUDY, prepare_study, study_path
from py_scripts.lib.model_training.training import train_model


def parse_args():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--study", default=DEFAULT_STUDY, help="DataLake study directory name")
    commands = parser.add_subparsers(dest="command", required=True)
    prepare = commands.add_parser("prepare", help="Freeze the source data and stream split")
    prepare.add_argument("--seed", type=int, default=13)
    prepare.add_argument("--sample-per-talent", type=int, default=100)
    train = commands.add_parser("train", help="Train and evaluate a new experiment in CT 106")
    backend = train.add_mutually_exclusive_group()
    backend.add_argument("--checkpoint", type=Path, help="ModernBERT snapshot path inside CT 106")
    backend.add_argument("--tune", action="store_true", help="Tune TF-IDF on validation streams")
    train.add_argument("--epochs", type=int, default=1)
    train.add_argument("--batch-size", type=int, default=16)
    train.add_argument("--context", choices=("target-only", "prior4"), default="prior4")
    train.add_argument("--model-run", type=validate_run_id, required=True)
    small_test = commands.add_parser(
        "small-training-test", help="Train, evaluate, and check model reload on a small CP13 sample",
    )
    small_test.add_argument("--checkpoint", type=Path, required=True)
    small_test.add_argument("--batch-size", type=int, default=1)
    small_test.add_argument("--model-run", type=validate_run_id, required=True)
    results = commands.add_parser("results", help="Read a completed NLP experiment")
    results.add_argument("--model-run", type=validate_run_id, required=True)
    check = commands.add_parser("check-nlp", help="Verify CT 106, frozen data, model paths and CUDA")
    for worker in (train, small_test, results, check):
        worker.add_argument("--worker-study-sha256", help=argparse.SUPPRESS)
    human = commands.add_parser("score-human")
    human.add_argument("completed_csv", type=Path)
    return parser.parse_args()


def run_worker(args, path):
    require_nlp_worker()
    if study_fingerprint(path) != args.worker_study_sha256:
        raise RuntimeError(f"CT 106 does not see the caller's frozen study at {path}")

    if args.command == "check-nlp":
        metadata, weights = experiment_paths("check")
        try:
            import torch
        except ImportError:
            torch = None
        return {
            "node": PVE_NODE, "container_id": CONTAINER_ID, "container": CONTAINER,
            "study_sha256": args.worker_study_sha256,
            "metadata_experiments": str(metadata.parent),
            "weights_experiments": str(weights.parent),
            "cuda": bool(torch and torch.cuda.is_available()),
            "gpu": torch.cuda.get_device_name() if torch and torch.cuda.is_available() else None,
        }
    metadata, weights = experiment_paths(args.model_run, require_cache=args.command in {"train", "small-training-test"})
    if args.command == "results":
        manifest = json.loads((metadata / "manifest.json").read_text(encoding="utf-8"))
        if manifest["study"]["sha256"] != args.worker_study_sha256:
            raise RuntimeError("The requested experiment used another frozen study")
        return {
            **json.loads((metadata / "metrics.json").read_text(encoding="utf-8")),
            "execution": manifest["execution"],
        }
    if args.command == "small-training-test":
        from py_scripts.lib.model_training.small_training_test import run_small_training_test

        return run_small_training_test(
            path, metadata, weights, checkpoint=args.checkpoint, batch_size=args.batch_size,
        )
    return train_model(
        path, metadata, weights, checkpoint=args.checkpoint, epochs=args.epochs,
        batch_size=args.batch_size, tune=args.tune, context=args.context,
    )


def main():
    args = parse_args()
    path = study_path(args.study)
    if args.command == "prepare":
        study = prepare_study(path, seed=args.seed, sample_per_talent=args.sample_per_talent)
        results = {
            "study_directory": str(path),
            "blind_sample": str(path / "blind_coding.csv"),
            "human_sample_size": study["human_sample_size"],
            "counts": study["counts"],
        }
    elif args.command == "score-human":
        results = human_agreement(path, args.completed_csv)
    elif args.worker_study_sha256 is not None:
        results = run_worker(args, path)
    else:
        uses_weights = args.command in {"train", "small-training-test"}
        if uses_weights:
            require_study_allowed()
        run_on_nlp(sys.argv[1:], path, verify_store=uses_weights)
        return
    print(json.dumps(results, indent=2, ensure_ascii=False))


if __name__ == "__main__":
    try:
        main()
    except (RuntimeError, OSError, ValueError) as exc:
        raise SystemExit(str(exc)) from exc
