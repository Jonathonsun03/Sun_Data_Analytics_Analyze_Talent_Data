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
    diagnostics = diagnostic_parsers(commands)
    for worker in (train, small_test, results, check, *diagnostics):
        worker.add_argument("--worker-study-sha256", help=argparse.SUPPRESS)
    human = commands.add_parser("score-human")
    human.add_argument("completed_csv", type=Path)
    return parser.parse_args()


def diagnostic_parsers(commands):
    audit = commands.add_parser("audit", help="Score the saved ModernBERT variants and prepare blind reviews")
    audit.add_argument("--recall-floor", type=float, default=0.65)
    agreement = commands.add_parser(
        "agreement-audit", help="Compare saved validation scores at maximum kappa",
    )
    agreement.add_argument("--inspect-run", type=validate_run_id, help="Review this run's disagreements")
    agreement.add_argument("--random-per-group", type=int, help="Sample this many errors per talent and error type")
    agreement.add_argument(
        "--model-run", type=validate_run_id, required=True, help="Saved context audit run ID",
    )
    review = commands.add_parser("review-audit", help="Summarize a completed blind validation review")
    fit = commands.add_parser("diagnostic-fit", help="Fit a validation-only data or encoder comparison")
    fit.add_argument("--checkpoint", type=Path, required=True)
    fit.add_argument("--architecture", choices=("modernbert", "deberta-v2"), default="modernbert")
    fit.add_argument("--context", choices=("target-only", "prior4"), default="prior4")
    fit.add_argument("--epochs", type=int, default=1)
    fit.add_argument("--batch-size", type=int, default=1)
    fit.add_argument("--recall-floor", type=float, default=0.65)
    variant = fit.add_mutually_exclusive_group()
    variant.add_argument("--streams-per-talent", type=int)
    variant.add_argument("--training-review-id", type=validate_run_id)
    targeted = commands.add_parser("targeted-fit", help="Refit the 12-stream control or weight frozen contrasts")
    targeted.add_argument("--example-set", type=validate_run_id, help="Frozen contrast set for the weighted fit")
    holdout = commands.add_parser("targeted-holdout", help="Compare two completed refits at their locked cutoffs")
    holdout.add_argument("--control-run", type=validate_run_id, required=True)
    holdout.add_argument("--weighted-run", type=validate_run_id, required=True)
    for command in (audit, review, fit, targeted, holdout):
        command.add_argument("--model-run", type=validate_run_id, required=True)
    return audit, agreement, review, fit, targeted, holdout


def diagnostic_worker(args, path):
    if args.command == "audit":
        from py_scripts.lib.model_training.troubleshooting import audit_runs

        return audit_runs(path, args.worker_study_sha256, args.model_run, args.recall_floor)
    if args.command == "agreement-audit":
        from py_scripts.lib.model_training.agreement_audit import agreement_audit

        require_study_allowed()
        return agreement_audit(
            path, args.worker_study_sha256, args.model_run, args.inspect_run, args.random_per_group,
        )
    if args.command in {"targeted-fit", "targeted-holdout"}:
        from py_scripts.lib.model_training.targeted_fit import evaluate_holdout, fit_targeted

        require_study_allowed()
        if args.command == "targeted-fit":
            return fit_targeted(path, args.worker_study_sha256, args.model_run, args.example_set)
        return evaluate_holdout(
            path, args.worker_study_sha256, args.model_run, args.control_run, args.weighted_run,
        )
    audit_id = args.model_run if args.command == "review-audit" else args.training_review_id
    audit_dir = None
    if audit_id is not None:
        audit_dir, _ = experiment_paths(audit_id, require_cache=False)
        report = json.loads((audit_dir / "metrics.json").read_text(encoding="utf-8"))
        if report["study_sha256"] != args.worker_study_sha256:
            raise ValueError("The review is from another frozen study")
    if args.command == "review-audit":
        from py_scripts.lib.model_training.troubleshooting_review import read_review, review_agreement

        require_study_allowed()
        return review_agreement(read_review(audit_dir, "validation"))
    from py_scripts.lib.model_training.troubleshooting_fit import fit_diagnostic

    metadata, weights = experiment_paths(args.model_run)
    require_study_allowed()
    return fit_diagnostic(path, metadata, weights, args, audit_dir)


def run_worker(args, path):
    require_nlp_worker()
    if study_fingerprint(path) != args.worker_study_sha256:
        raise RuntimeError(f"CT 106 does not see the caller's frozen study at {path}")

    diagnostics = ["audit", "agreement-audit", "review-audit", "diagnostic-fit", "targeted-fit", "targeted-holdout"]
    if args.command in diagnostics:
        return diagnostic_worker(args, path)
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
            "diagnostics": diagnostics,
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
        uses_weights = args.command in {
            "train", "small-training-test", "audit", "diagnostic-fit", "targeted-fit", "targeted-holdout",
        }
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
