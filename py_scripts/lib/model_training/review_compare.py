"""Compare locked human labels to saved validation decisions on CT 106."""

import inspect
import json
import os
import subprocess

from py_scripts.lib.model_training.nlp_remote import (
    CONTAINER, CONTAINER_ID, PVE_NODE, ensure_nlp_ready, worker_command,
)


def score_on_ct():
    import json
    import sys
    sys.path.insert(0, sys.argv[1])
    from py_scripts.lib.model_training.agreement import compare
    from py_scripts.lib.model_training.agreement_audit import align_scores, saved_manifest
    from py_scripts.lib.model_training.nlp_remote import require_nlp_worker, study_fingerprint
    from py_scripts.lib.model_training.source import require_study_allowed
    from py_scripts.lib.model_training.study import study_path
    from py_scripts.lib.model_training.training import load_examples
    from py_scripts.lib.utils.env import load_repo_env

    load_repo_env()
    require_nlp_worker()
    require_study_allowed()
    request = json.load(sys.stdin)
    study = study_path()
    digest = study_fingerprint(study)
    if request["digest"] != digest:
        raise ValueError("Study changed")
    run = request["run"]
    folder, manifest, checksum = saved_manifest(run, digest)
    if manifest.get("experiment_type") == "studio_validation":
        from py_scripts.lib.model_training.nlp_artifacts import file_checksum
        if file_checksum(folder / "validation_predictions.csv") != manifest["artifacts"]["validation_sha256"]:
            raise ValueError("Validation prediction checksum mismatch")
    rows = load_examples(study)
    valid = rows.loc[rows["split"].eq("validation")]
    column = "diagnostic_probability" if run == "cp13-round4-large-002" else "probability"
    saved = align_scores(valid, folder / "validation_predictions.csv", {column: "score"})
    batch = saved.set_index("item_id").loc[list(request["labels"])]
    cutoff = request.get("cutoff") if request.get("cutoff") is not None else manifest["hyperparameters"]["threshold"]
    model = batch["score"].ge(cutoff).astype(int).tolist()
    archive = batch["archived_label"].astype(int).tolist()
    human = list(request["labels"].values())
    groups = request.get("groups") or []
    grouped = {}
    for group in sorted(set(groups)):
        indices = [i for i, value in enumerate(groups) if value == group]
        grouped[group] = compare([human[i] for i in indices], [model[i] for i in indices])
    metrics = json.loads((folder / "metrics.json").read_text())
    selection = metrics.get("selection") or {}
    training = dict(rows=metrics.get("training_rows", selection.get("training_rows")),
                    streams=metrics.get("training_streams", len(selection.get("training_videos", []))),
                    context=metrics.get("context"))
    if manifest.get("experiment_type") == "studio_validation":
        training.update(validation=metrics["validation"], reload=metrics["reload_verified"])
    print(json.dumps({
        "batchMetrics": grouped, "training": training,
        "run": run, "manifest": checksum, "cutoff": cutoff,
        "model": model, "archive": archive,
        "machine": compare(human, model), "original": compare(human, archive),
    }))


def compare_locked(digest, labels, run="cp13-round3-001-control", cutoff=None, groups=None):
    checkout = os.environ.get(
        "CP13_TROUBLESHOOTING_CHECKOUT_IN_CT106", "/opt/sun-data-analytics-cp13-troubleshooting"
    )
    source = inspect.getsource(score_on_ct) + "\nscore_on_ct()"
    command = worker_command([], verify_store=True, python_source=source, checkout_root=checkout)
    ensure_nlp_ready(command[:-1], PVE_NODE, CONTAINER_ID, CONTAINER)
    result = subprocess.run(
        command, input=json.dumps({"digest": digest, "labels": labels, "run": run, "cutoff": cutoff, "groups": groups}),
        text=True, capture_output=True, timeout=120, check=True,
    )
    return json.loads(result.stdout)
