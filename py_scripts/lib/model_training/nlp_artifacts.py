"""Locate CT 106 experiment metadata and mounted model weights."""

import hashlib
import os
import re
import subprocess
from contextlib import contextmanager
from pathlib import Path

from py_scripts.lib.model_training.nlp_remote import (
    DEFAULT_CACHE_MOUNT, MODEL_STORE_PROOF_ENV, MODEL_STORE_UUID, require_nlp_worker,
)
from py_scripts.lib.model_training.study import new_directory

CONSTRUCT = "affectionate-appraisal-and-thanks"
MODEL_TREE = Path("nlp-inference/Models/qualitative-codes")


def validate_run_id(run_id):
    if not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9_.-]*", run_id):
        raise ValueError("Model run ID must be a single directory name")
    return run_id


def experiment_paths(run_id, *, require_cache=True):
    require_nlp_worker()
    run_id = validate_run_id(run_id)
    repo = Path(os.environ.get("QUALITATIVE_NLP_SERVICE_ROOT", "/opt/nlp-inference"))
    cache_mount = Path(os.environ.get("QUALITATIVE_NLP_CACHE_MOUNT", DEFAULT_CACHE_MOUNT))
    if not repo.is_absolute() or not repo.is_dir():
        raise FileNotFoundError(f"CT 106 service checkout unavailable: {repo}")
    if require_cache:
        if not cache_mount.is_absolute() or subprocess.run(
            ["findmnt", "-rn", "--mountpoint", str(cache_mount)], capture_output=True,
        ).returncode:
            raise RuntimeError(f"CT 106 model cache is unavailable as a mount: {cache_mount}")
    relative = Path("Models/qualitative-codes") / CONSTRUCT / "experiments" / run_id
    return repo / relative, cache_mount / "nlp-inference" / relative


def verify_experiment_storage(weights_dir, checkpoint):
    require_nlp_worker()
    if os.environ.get(MODEL_STORE_PROOF_ENV) != MODEL_STORE_UUID:
        raise RuntimeError("The launcher did not verify the dedicated Proxmox model disk")
    mount = Path(os.environ.get("QUALITATIVE_NLP_CACHE_MOUNT", DEFAULT_CACHE_MOUNT)).resolve()
    tree = mount / MODEL_TREE
    resolved_weights = weights_dir.resolve()
    if tree.resolve() != tree or not resolved_weights.is_relative_to(tree):
        raise ValueError("The fitted model destination must resolve inside the dedicated model tree")
    parent = next(path for path in (resolved_weights, *resolved_weights.parents) if path.exists())
    device = mount.stat().st_dev
    if parent.stat().st_dev != device:
        raise ValueError("The fitted destination uses another filesystem")
    if checkpoint is not None:
        if not checkpoint.is_absolute():
            raise ValueError("Supply an absolute CT106 base checkpoint path")
        snapshot = checkpoint.resolve(strict=True)
        if not snapshot.is_dir() or not snapshot.is_relative_to(tree):
            raise ValueError("Materialize the base checkpoint inside the dedicated model tree")
        for entry in snapshot.iterdir():
            if (
                not entry.is_file() or not entry.resolve().is_relative_to(tree)
                or entry.stat().st_dev != device
            ):
                raise ValueError(f"Base checkpoint is not a flat local snapshot: {entry.name}")


@contextmanager
def new_experiment(metadata_dir, weights_dir):
    """Publish weights first. A published metadata directory marks a complete run."""
    require_nlp_worker()
    # The CT worker has scoped study access rather than the analytics raw mount.
    with (
        new_directory(metadata_dir, require_raw_root=False) as metadata,
        new_directory(weights_dir, require_raw_root=False) as weights,
    ):
        model_dir = weights / "model"
        model_dir.mkdir()
        yield metadata, model_dir


def checkpoint_files(checkpoint):
    """Fingerprint the files presented to the local Transformers loader."""
    if checkpoint is None:
        return None
    checkpoint = checkpoint.resolve(strict=True)
    return {
        "path": str(checkpoint),
        "files": {
            path.name: file_checksum(path)
            for path in sorted(checkpoint.iterdir())
            if path.is_file() and path.suffix in {".json", ".safetensors", ".bin", ".model", ".txt"}
        },
    }


def file_checksum(path):
    with path.open("rb") as source:
        return hashlib.file_digest(source, "sha256").hexdigest()


def run_manifest(study_dir, study, metadata_dir, weights_dir, model_dir, checkpoint, report):
    from importlib.metadata import version

    from py_scripts.lib.model_training.nlp_remote import CONTAINER, CONTAINER_ID, PVE_NODE, study_fingerprint
    from py_scripts.lib.utils.repo_paths import find_repo_root

    root = find_repo_root(Path(__file__))
    revision = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
    source_files = [
        *sorted(Path(__file__).parent.glob("*.py")),
        root / "py_scripts/run/model_training/cp13.py",
    ]
    packages = ["pandas", "numpy", "scikit-learn"]
    runtime = {"device": "cpu"}
    hyperparameters = {key: report[key] for key in ("epochs", "batch_size", "context", "threshold", "selection")}
    if report["backend"] in {"modernbert", "deberta-v2"}:
        import torch

        from py_scripts.lib.model_training.modernbert import LEARNING_RATE, MAX_LENGTH

        packages.extend(["torch", "transformers"])
        gpu = torch.cuda.get_device_properties(torch.cuda.current_device())
        runtime = {"device": "cuda", "gpu": gpu.name, "gpu_uuid": str(getattr(gpu, "uuid", ""))}
        hyperparameters.update(learning_rate=LEARNING_RATE, max_length=MAX_LENGTH)
        if report["backend"] == "modernbert":
            hyperparameters.update(attention="eager", reference_compile=False)
        else:
            hyperparameters["training_dtype"] = "float32"
    return {
        "run_id": metadata_dir.name,
        "experiment_type": report.get("experiment_type", "full"),
        "execution": {"node": PVE_NODE, "container_id": CONTAINER_ID, "container": CONTAINER, **runtime},
        "study": {
            "id": study_dir.name, "sha256": study_fingerprint(study_dir), "dataset_id": study["dataset_id"],
            "codebook_id": study["codebook_id"], "codebook_version": study["rubric"]["version"],
            "codebook_checksum": study["rubric"]["checksum"], "code_id": study["code_id"],
            "seed": study["seed"], "source_pipeline_runs": study["source_pipeline_runs"],
            "video_split": study["video_split"],
        },
        "base_checkpoint": checkpoint,
        "backend": report["backend"],
        "hyperparameters": hyperparameters,
        "code_revision": revision,
        "source_sha256": {str(path.relative_to(root)): file_checksum(path) for path in source_files},
        "dependencies": {name: version(name) for name in packages},
        "artifacts": {
            "model_dir": str(weights_dir / "model"),
            "model_sha256": {
                path.name: file_checksum(path) for path in sorted(model_dir.iterdir()) if path.is_file()
            },
            "metrics": "metrics.json",
            **({"test_predictions": "test_predictions.csv"} if "test" in report else {}),
        },
    }
