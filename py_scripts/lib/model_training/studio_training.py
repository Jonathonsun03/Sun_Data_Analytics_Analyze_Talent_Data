"""Read-only label inventories for the Studio training preview."""

import hashlib
import json
from collections import Counter, defaultdict

from py_scripts.lib.model_training.studio_splits import SPLITS, catalog_roles, positions
from py_scripts.lib.model_training.nlp_remote import study_fingerprint
from py_scripts.lib.model_training.source import require_study_allowed
from py_scripts.lib.model_training.studio_reports import locked_sample, selected_rows
from py_scripts.lib.model_training.studio_sample import frozen_path, frozen_rubric
from py_scripts.lib.talent_lifecycle.policy import require_allowed


def frozen_inventory():
    require_study_allowed()
    root = frozen_path()
    groups, totals, labels = {}, Counter(), defaultdict(Counter)
    with (root / "private/examples.jsonl").open() as rows:
        for line in rows:
            row = json.loads(line)
            video, split = row["video_id"], row["split"]
            if groups.setdefault(video, split) != split:
                raise ValueError("Frozen stream appears in more than one group.")
            totals[video] += 1
            if split == "train":
                labels[video][row["archived_label"]] += 1
    return groups, totals, labels, study_fingerprint(root)


def membership(dataset, frozen):
    ids = dataset.get("ids")
    if dataset["source"] == "cp13":
        if not ids:
            return frozen
        lookup = {hashlib.sha256(v.encode()).hexdigest()[:10]: v for v in frozen}
        return {lookup[key]: frozen[lookup[key]] for key in ids if key in lookup}
    return catalog_roles(dataset)


def selections(directory, current, frozen, digest):
    records = [current, dict(source="cp13", name="Frozen CP13")]
    for source, collection in (("catalog", "studio.stream-samples.1"), ("cp13", "studio.cp13-v1.selection.1")):
        records.extend(dict(item, source=source) for item in directory[collection]["items"])
    seen = set()
    for record in records:
        source = record["source"]
        groups = membership(record, frozen)
        if len(groups) != len(record.get("ids") or groups):
            continue
        checksum = record.get("checksum", digest) if source == "cp13" else None
        identity = json.dumps([source, checksum, sorted(groups.items())])
        key = hashlib.sha256(identity.encode()).hexdigest()
        if key not in seen:
            seen.add(key)
            yield record["name"], key, source, groups, checksum


def human_inventory(root, rubric, digest, frozen):
    decisions = defaultdict(set)
    protected = {video for video, split in frozen.items() if split != "train"}
    for path in root.glob("*/review.json"):
        study = json.loads(path.read_text())
        config = study["config"]
        if study.get("parent") or config["rubric"] != rubric:
            continue
        dataset = config["dataset"]
        source = dataset["source"]
        if source == "cp13" and dataset.get("checksum") != digest:
            continue
        groups = membership(dataset, frozen)
        protected.update(v for v, group in groups.items() if group != "train")
        if config["split"] not in ("train", "mixed"):
            continue
        for code, channel in study["channels"]:
            require_allowed(code, channel)
        sample = json.loads((path.parent / "sample.json").read_text())
        sample.setdefault("edges", [len(study["answers"])])
        primary, _, _ = locked_sample(study, sample)
        primary = positions(study, sample, primary, "train")
        for i, row in selected_rows(path.parent, sample, primary).items():
            video = row.get("video")
            if groups.get(video) == "train":
                decisions[source, video, row["id"]].add(int(study["answers"][i]["value"]))
    return decisions, protected


def summarize(groups, source, decisions, protected, labels, totals):
    training = {v for v, group in groups.items() if group == "train"}
    eligible = training - protected
    human, automated = Counter(), Counter()
    per_video = defaultdict(Counter)
    conflicts = 0
    for (origin, video, _), values in decisions.items():
        if origin == source and video in eligible:
            if len(values) == 1:
                human.update(values)
                per_video[video].update(values)
            else:
                conflicts += 1
    for video in eligible:
        automated.update(labels.get(video, {}))
    sizes = [sum(group == split for group in groups.values()) for split in SPLITS]
    rows = [sum(totals[v] for v in groups if groups[v] == split) for split in SPLITS] if totals is not None else None
    coverage = {}
    for video, role in groups.items():
        info = dict(messages=totals[video] if totals is not None else None)
        if role == "train":
            archive = labels.get(video, Counter()) if video in eligible else Counter()
            info.update(protected=video in protected,
                        human=dict(yes=per_video[video][1], no=per_video[video][0]),
                        automated=dict(yes=archive.get(1, 0), no=archive.get(0, 0)))
        coverage[video] = info
    return dict(coverage=coverage, streams=sizes, rows=rows, conflicts=conflicts, excluded=len(training - eligible),
                human=dict(yes=human[1], no=human[0]), automated=dict(yes=automated[1], no=automated[0]))


def training_inventory(root, config, library):
    frozen, totals, labels, digest = frozen_inventory()
    rubric = config["rubric"]
    matches = rubric == frozen_rubric()
    decisions, protected = human_inventory(root, rubric, digest, frozen)
    results = []
    for name, key, source, groups, checksum in selections(library, config["dataset"], frozen, digest):
        valid = source == "cp13" and checksum == digest
        archived = labels if matches and valid else {}
        info = summarize(groups, source, decisions if valid or source == "catalog" else {},
                         protected, archived, totals if valid else None)
        results.append(dict(info, members=groups, key=key, name=name, source=source, compatible=matches and valid))
    return results


def study_examples(directory, state, manifest, dataset):
    """Return locked first decisions for this study only, grouped by stream role."""
    examples = {"train": [], "validation": []}
    if state.get("parent"):
        return examples
    primary, _, _ = locked_sample(state, manifest)
    rows = selected_rows(directory, manifest, primary)
    seen = set()
    for role in examples:
        for i in positions(state, manifest, primary, role):
            row = rows[i]
            video = row.get("video")
            if dataset["members"].get(video) != role:
                raise ValueError("Saved stream assignments disagree with the study dataset.")
            if role == "train" and dataset["coverage"][video]["protected"]:
                continue
            key = (video, row["id"])
            if key in seen:
                raise ValueError("Duplicate source message in the study.")
            seen.add(key)
            examples[role].append((row, int(state["answers"][i]["value"])))
    return examples
