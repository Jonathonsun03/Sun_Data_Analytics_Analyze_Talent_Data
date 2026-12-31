"""Self-contained CT 106 entrypoints sent by the Studio coordinator."""


def fit_encoder(request, train, valid, checkpoint, model_dir):
    import gc
    import numpy as np
    from transformers import set_seed
    from py_scripts.lib.model_training import modernbert as encoder
    from py_scripts.lib.model_training.agreement import compare, threshold_for_kappa

    settings = request["settings"]
    encoder.MAX_LENGTH = settings["length"]
    tuning = valid
    if "sample" in settings:
        tuning = valid.loc[valid.video_id.isin(settings["sample"]["validation"])]
    set_seed(settings["seed"])
    model, tokenizer, device, torch = encoder.load_modernbert(checkpoint)
    optimizer = torch.optim.AdamW(model.parameters(), lr=settings["rate"])
    if settings["weight"] == "Balanced":
        counts = train.archived_label.value_counts()
        train["training_weight"] = train.archived_label.map(len(train) / (2 * counts))
    best, chosen, history = -2, 0, []
    for epoch in range(1, settings["epochs"] + 1):
        print(f"epoch {epoch}", flush=True)
        shuffled = train.sample(frac=1, random_state=(settings["seed"] + epoch - 1) % 2**32)
        train_epoch(model, tokenizer, optimizer, shuffled, 1, device, torch, "prior4")
        scores = np.asarray(encoder.predict_probabilities(model, tokenizer, tuning, 1, device, torch, "prior4"))
        cutoff = settings["cutoff"]
        if cutoff is None:
            cutoff = float(threshold_for_kappa(tuning.archived_label, scores))
        metric = compare(tuning.archived_label, (scores >= cutoff).astype(int))
        history.append(dict(epoch=epoch, cutoff=cutoff, kappa=metric["kappa"]))
        if not settings["patience"] or metric["kappa"] > best:
            best, chosen, selected = metric["kappa"], epoch, scores
            model.save_pretrained(model_dir)
            tokenizer.save_pretrained(model_dir)
        elif epoch - chosen >= settings["patience"]:
            break
    del model, optimizer
    gc.collect()
    torch.cuda.empty_cache()
    print("reload", flush=True)
    model, tokenizer, device, torch = encoder.load_modernbert(model_dir)
    restored = np.asarray(encoder.predict_probabilities(model, tokenizer, valid, 1, device, torch, "prior4"))
    threshold = history[chosen-1]["cutoff"]
    check = restored[valid.index.isin(tuning.index)]
    if not np.allclose(selected, check, rtol=0, atol=1e-5) or not np.array_equal(
        selected >= threshold, check >= threshold
    ):
        raise RuntimeError("Reload mismatch")
    return restored, dict(epoch=chosen, history=history, rule="Archived validation", **settings)


def encoder_worker():
    import hashlib
    import json
    import sys
    sys.path.insert(0, sys.argv[1])
    from py_scripts.lib.utils.env import load_repo_env
    from py_scripts.lib.model_training.nlp_remote import require_nlp_worker, reserve_nlp_machine, study_fingerprint
    from py_scripts.lib.model_training.nlp_artifacts import (
        checkpoint_files, experiment_paths, file_checksum, new_experiment, run_manifest, verify_experiment_storage,
    )
    from py_scripts.lib.model_training.source import require_study_allowed
    from py_scripts.lib.model_training.study import study_path, write_json
    from py_scripts.lib.model_training.training import load_examples
    from py_scripts.lib.model_training.agreement import compare

    load_repo_env()
    require_nlp_worker()
    require_study_allowed()
    request = json.load(sys.stdin)
    if hashlib.sha256(json.dumps(request["labels"], sort_keys=True).encode()).hexdigest() != request["labels_hash"]:
        raise ValueError("Training labels changed")
    path = study_path()
    if study_fingerprint(path) != request["digest"]:
        raise ValueError("Study changed")
    meta, weights = experiment_paths(request["run"])
    checkpoint = weights.parents[2] / "base-checkpoints/modernbert-base/8949b909ec900327062f0ebf497f51aef5e6f0c8"
    verify_experiment_storage(weights, checkpoint)
    import torch
    if not torch.cuda.is_available() or torch.cuda.mem_get_info()[0] < 5 * 1024**3:
        print("busy", flush=True)
        return
    with reserve_nlp_machine(), new_experiment(meta, weights) as (folder, model):
        study = json.loads((path / "study.json").read_text())
        rows = load_examples(path)
        train, valid = encoder_rows(rows, request)
        scores, selection = fit_encoder(request, train, valid, checkpoint, model)
        require_study_allowed()
        cutoff = selection["history"][selection["epoch"]-1]["cutoff"]
        predictions = valid[["item_id", "video_id", "talent_code", "archived_label"]].copy()
        predictions["probability"] = scores
        predictions["model_label"] = (scores >= cutoff).astype(int)
        output = folder / "validation_predictions.csv"
        predictions.to_csv(output, index=False)
        metrics = dict(backend="modernbert", experiment_type="studio_validation", threshold=cutoff,
                       training_rows=len(train), training_streams=int(train.video_id.nunique()),
                       selection=selection, context="prior4", epochs=len(selection["history"]), batch_size=1,
                       reload_verified=True, validation=compare(valid.archived_label, predictions.model_label))
        manifest = run_manifest(path, study, meta, weights, model, checkpoint_files(checkpoint), metrics)
        manifest["hyperparameters"].update(learning_rate=selection["rate"], max_length=selection["length"],
                                           seed=selection["seed"], speaker=selection["speaker"])
        manifest["source_sha256"]["studio_dispatch"] = request["source_hash"]
        manifest["artifacts"].update(validation_predictions=output.name, validation_sha256=file_checksum(output),
                                     training_labels_sha256=request["labels_hash"])
        write_json(folder / "metrics.json", metrics)
        write_json(folder / "manifest.json", manifest)
    print("verified "+request["run"], flush=True)


def encoder_rows(rows, request):
    if not rows.item_id.is_unique or rows.groupby("video_id").split.nunique().max() != 1:
        raise ValueError("Invalid frozen split")
    train = rows.loc[rows.split.eq("train")].copy()
    valid = rows.loc[rows.split.eq("validation")].copy()
    plan = request["settings"].get("sample")
    if plan:
        for role in ("train", "validation", "test"):
            if not plan[role] or not set(plan[role]) <= set(rows.loc[rows.split.eq(role), "video_id"]):
                raise ValueError("Stream outside assigned group")
        train = train.loc[train.video_id.isin(plan["train"])].copy()
    if request["settings"]["source"] == "combined":
        labels = request["labels"]
        if (plan or not labels or not set(labels).issubset(train.item_id)
                or not set(labels.values()) <= {0, 1}):
            raise ValueError("Invalid human overrides outside training split")
        mask = train.item_id.isin(labels)
        train.loc[mask, "archived_label"] = train.loc[mask, "item_id"].map(labels)
    elif plan or request["settings"]["source"] == "human":
        labels = request["labels"]
        train = train.loc[train.item_id.isin(labels)].copy()
        if len(train) != len(labels):
            raise ValueError("Labels outside training split")
        chosen = train.item_id.map(labels)
        if plan and (chosen.sum() != plan["yes"] or len(chosen)-chosen.sum() != plan["no"]):
            raise ValueError("Training counts changed")
        if request["settings"]["source"] == "automated" and not chosen.eq(train.archived_label).all():
            raise ValueError("Archived labels changed")
        train["archived_label"] = chosen
    if set(train.archived_label) != {0, 1} or set(valid.archived_label) != {0, 1}:
        raise ValueError("Both classes required")
    if request["settings"]["speaker"] == "Enabled":
        for group in (train, valid):
            group["target_text"] = group.target.map(lambda part: f"{part['speaker']}: {part['text']}")
            group["context_text"] = group.context.map(lambda parts: "\n".join(
                f"{p['source']} {p['speaker']}: {p['text']}" for p in parts))
    return train, valid
