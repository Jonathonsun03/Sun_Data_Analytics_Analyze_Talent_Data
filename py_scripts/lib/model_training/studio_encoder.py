"""Validate CP13 settings, freeze training decisions and dispatch to authenticated CT 106."""

import hashlib
import inspect
import json
import re
import subprocess

from py_scripts.lib.model_training import studio_encoder_worker as worker
from py_scripts.lib.model_training.nlp_remote import CONTAINER, CONTAINER_ID, PVE_NODE, ensure_nlp_ready, worker_command
from py_scripts.lib.model_training.studio_sample import frozen_rubric
from py_scripts.lib.model_training.studio_sampling import freeze_sample
from py_scripts.lib.model_training.studio_training import frozen_inventory, human_inventory

CONFIRM = "cp13-studio-modernbert-base"


def settings_for(state, data):
    config = state["config"]
    dataset = config.get("dataset", {})
    if (data.get("confirm") != CONFIRM or data.get("revision") != state["revision"]
            or state.get("parent") or config["split"] not in ("mixed", "validation")
            or dataset.get("source") != "cp13" or dataset.get("ids")
            or config["rubric"] != frozen_rubric()):
        raise ValueError("Open the full frozen CP13 validation or mixed study and confirm ModernBERT.")
    raw = data.get("settings")
    if not isinstance(raw, dict):
        raise ValueError("Missing ModernBERT settings.")
    choices = dict(base=["ModernBERT-base"], source=["human", "automated", "combined"], speaker=["Enabled", "Disabled"],
                   weight=["Balanced", "None"], context=["4"], batchSize=["1"],
                   stop=["Disabled", "After 2 epochs without improvement"],
                   threshold=["Calibrate κ on validation", "Fixed probability"])
    if any(raw.get(k) not in values for k, values in choices.items()):
        raise ValueError("Use ModernBERT-base, four prior rows, batch size 1 and a supported training source.")
    try:
        settings = {k:raw[k] for k in choices}
        for key, low, high in (("epochs", 1, 10), ("length", 8, 512), ("seed", 0, 4294967295)):
            settings[key] = int(str(raw[key]))
            if not low <= settings[key] <= high:
                raise ValueError()
        settings["rate"] = float(raw["rate"])
        if not 1e-9 <= settings["rate"] <= .001:
            raise ValueError()
        settings["patience"] = 0 if raw["stop"] == "Disabled" else 2
        settings["cutoff"] = None
        if raw["threshold"] == "Fixed probability":
            settings["cutoff"] = float(raw["cutoff"])
            if not 0 <= settings["cutoff"] <= 1:
                raise ValueError()
        if "sample" in raw:
            settings["sample"] = raw["sample"]
        return settings
    except (KeyError, TypeError, ValueError, OverflowError) as exc:
        raise ValueError("Check learning rate, cutoff, seed, epochs (1–10) and token length (8–512).") from exc


def prepare(directory, state, settings, run, write):
    frozen, totals, _, digest = frozen_inventory()
    if state["config"]["dataset"].get("checksum") != digest:
        raise ValueError("Frozen CP13 dataset changed.")
    labels = {}
    decisions, protected = human_inventory(directory.parent, state["config"]["rubric"], digest, frozen)
    if settings["source"] in ("human", "combined"):
        labels = {item: next(iter(values)) for (source, video, item), values in decisions.items()
                  if source == "cp13" and frozen.get(video) == "train" and video not in protected
                  and len(values) == 1}
        if settings["source"] == "combined":
            if "sample" in settings or not labels:
                raise ValueError("Combined training needs locked human training labels and the full CP13 dataset.")
            if any(len(v) > 1 for (src, video, _), v in decisions.items()
                   if src == "cp13" and frozen.get(video) == "train" and video not in protected):
                raise ValueError("Resolve conflicting human training decisions before combining labels.")
        elif set(labels.values()) != {0, 1}:
            raise ValueError("Lock both Yes and No training decisions for CP13 before training.")
    if "sample" in settings:
        labels = freeze_sample(settings, frozen, protected, labels)
    elif settings["source"] != "human" and any(v in protected for v, role in frozen.items() if role == "train"):
        raise ValueError("Training streams overlap protected studies. Review dataset assignments.")
    settings["humanCount"] = len(labels) if settings["source"] != "automated" else 0
    settings["rowCount"] = (len(labels) if "sample" in settings or settings["source"] == "human"
                            else sum(totals[v] for v in frozen if frozen[v] == "train"))
    payload = dict(settings=settings, run=run, digest=digest, labels=labels,
                   labels_hash=hashlib.sha256(json.dumps(labels, sort_keys=True).encode()).hexdigest())
    write(directory / (run + ".inputs.json"), payload)


def dispatch_source():
    # CT 106's original checkout predates per-example weighting.
    from py_scripts.lib.model_training.modernbert import train_epoch

    return "\n".join((
        inspect.getsource(worker), inspect.getsource(train_epoch),
        "import sys", "sys.path.insert(0, sys.argv[1])",
        "from py_scripts.lib.model_training.modernbert import encode_batch",
        "from py_scripts.lib.model_training.source import require_study_allowed",
        "encoder_worker()",
    ))


def train(directory, job, progress, write):
    run = job["run"]
    payload = json.loads((directory / (run + ".inputs.json")).read_text())
    if payload["run"] != run or payload["settings"] != job["settings"]:
        raise ValueError("Training snapshot changed.")
    source = dispatch_source()
    payload["source_hash"] = hashlib.sha256(source.encode()).hexdigest()
    command = worker_command([], verify_store=True, python_source=source)
    progress("Connecting to the NLP host and waiting for CT 106. Waking the host if needed.")
    try:
        ensure_nlp_ready(command[:-1], PVE_NODE, CONTAINER_ID, CONTAINER)
    except (OSError, RuntimeError, ValueError, subprocess.SubprocessError) as exc:
        raise ValueError("NLP host or CT 106 unavailable. Check hardware status and Wake-on-LAN. Training did not start.") from exc
    progress("CT 106 connected. Checking GPU, storage and checkpoint.")
    verified = False
    with subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                          stderr=subprocess.DEVNULL, text=True) as child:
        json.dump(payload, child.stdin)
        child.stdin.close()
        for line in child.stdout:
            event = line.strip()
            if re.fullmatch(r"epoch [0-9]+", event):
                progress(f"Epoch {event.split()[1]} of {job['settings']['epochs']} started.")
            elif event == "reload":
                progress("Checking predictions after reloading the selected checkpoint.")
            elif event == "busy":
                raise ValueError("CUDA unavailable or less than 5 GiB free. Retry when the GPU is available.")
            elif event == "verified "+run:
                verified = True
        if child.wait() or not verified:
            raise ValueError("ModernBERT run unconfirmed. Check CT 106, GPU capacity, storage and checkpoint.")
    write(directory / (run + ".verified.json"), dict(run=run, settings=job["settings"]))
