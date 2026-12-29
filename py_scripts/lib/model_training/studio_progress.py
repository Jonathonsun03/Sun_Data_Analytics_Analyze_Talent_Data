"""Study summaries, stopping criteria and descriptive history for Studio."""

import json
from datetime import datetime, timezone

from py_scripts.lib.model_training.studio_notes import read_notes
from py_scripts.lib.model_training.studio_splits import counts
from py_scripts.lib.model_training.studio_reports import RUNS, finalized, locked_sample, reliability
from py_scripts.lib.model_training.studio_recheck import recheck_result

DEFAULTS = dict(kappa=0.70, lines=None, positives=None, mode="any", manual=False, reason="")


def set_criteria(state, criteria):
    if not isinstance(criteria, dict) or set(criteria) != set(DEFAULTS):
        raise ValueError("Missing completion settings.")
    for key in ("lines", "positives"):
        n = criteria[key]
        if n is not None and (type(n) is not int or n < 1):
            raise ValueError("Line and positive goals must be positive integers.")
    kappa = criteria["kappa"]
    if kappa is not None and (type(kappa) not in (int, float) or not -1 <= kappa <= 1):
        raise ValueError("Kappa must be between -1 and 1.")
    if criteria["mode"] not in ("any", "all") or type(criteria["manual"]) is not bool:
        raise ValueError("Invalid stopping rule.")
    reason = criteria["reason"]
    if not isinstance(reason, str) or len(reason) > 300 or (criteria["manual"] and not reason.strip()):
        raise ValueError("Record a brief reason for manual completion.")
    state["criteria"] = criteria
    state.setdefault("criteriaHistory", []).append(dict(criteria, saved=datetime.now(timezone.utc).isoformat()))
    state["revision"] += 1


def history(directory):
    records = []
    for path in directory.glob("comparison-*.json"):
        saved = json.loads(path.read_text())
        variant = saved.get("variant", saved["run"])
        if saved["run"]+"@sweep" in RUNS and saved["cutoff"] == RUNS[saved["run"]+"@sweep"]:
            variant = saved["run"]+"@sweep"
        records.append(dict(variant=variant, created=saved["created"], cutoff=saved["cutoff"],
                            sample=saved["sample"], metrics=saved["machine"]))
    return sorted(records, key=lambda row: row["created"])


def delays(pairs, answers, reference=None):
    intervals = []
    for first, second in pairs:
        before = (reference if reference is not None else answers)[first].get("saved")
        after = answers[second].get("saved")
        if before and after:
            seconds = (datetime.fromisoformat(after) - datetime.fromisoformat(before)).total_seconds()
            if seconds >= 0:
                intervals.append(round(seconds))
    return intervals


def evidence(state, manifest):
    answers = state["answers"]
    primary, pairs, batches = locked_sample(state, manifest)
    if state.get("parent"):
        human = recheck_result(manifest, answers) if state["locked"] else {"pairs": 0}
        pairs = [(i,i) for i in primary] if state["locked"] else []
    else:
        human = reliability(pairs, answers)
    if pairs:
        human["delays"] = delays(pairs, answers, manifest.get("reference"))
    return dict(bySplit=counts(state, manifest, primary), primary=len(primary), positives=sum(answers[i]["value"] == "1" for i in primary),
                batches=batches, human=human, criteria=state.get("criteria") or
                dict(DEFAULTS, kappa=state.get("kappaTarget", 0.7)))


def linked_checks(directory):
    checks = []
    for path in directory.parent.glob("*/review.json"):
        item = json.loads(path.read_text())
        if item.get("parent") != directory.name:
            continue
        check = dict(id=item["id"], created=item["created"], total=len(item["answers"]), locked=item["locked"])
        if item["locked"]:
            manifest = json.loads((path.parent / "sample.json").read_text())
            result = recheck_result(manifest, item["answers"])
            check.update(kappa=result["kappa"], observed=result["observed"])
        checks.append(check)
    return sorted(checks, key=lambda row:row["created"], reverse=True)


def enrich_report(directory, state, manifest, result):
    result.update(evidence(state, manifest))
    result["history"] = history(directory)
    if not state.get("parent"):
        annotations = read_notes(directory)
        for record in result["history"]:
            record["notes"] = annotations.get(record["sample"], [])
    result["checks"] = linked_checks(directory)
    return result


def study_summary(path):
    state = json.loads(path.read_text())
    config, answers = state["config"], state["answers"]
    rubric = config["rubric"]
    # Legacy reviews have timestamped decisions but no study-level updated field.
    updated = state.get("updated") or max(
        [state["created"], *(a["saved"] for a in answers if a and a.get("saved"))]
    )
    manifest = json.loads((path.parent / "sample.json").read_text())
    manifest.setdefault("edges",[len(answers)])
    progress = evidence(state, manifest)
    saved = history(path.parent)
    current = [r for r in saved if r["metrics"]["n"] == progress["bySplit"]["validation"]["n"]]
    model = current[-1] if current else None
    return dict(parent=state.get("parent"), humanKappa=progress["human"].get("kappa"), lines=progress["primary"],
                modelKappa=model["metrics"]["kappa"] if model else None,
                completed=progress["criteria"]["manual"], revision=state["revision"], id=state["id"], name=config["name"], created=state["created"], updated=updated,
                code=rubric.get("code", ""), label=rubric.get("name", ""), book=rubric.get("book", ""),
                version=rubric.get("version", ""), dataset=config.get("dataset", {}).get("name", ""),
                final=sum(finalized(state, a) for a in answers), batches=config["batches"],
                target=state.get("target"), archived=state.get("archived", False),
                locked=state["locked"], done=sum(map(bool, answers)), total=len(answers))
