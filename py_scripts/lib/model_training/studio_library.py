"""Revisioned working drafts and dataset recipes for the private Studio."""

import fcntl
import json
import re

COLLECTIONS = {
    "studio.chat-personality.v101.drafts.1": "drafts",
    "studio.stream-samples.1": "catalog",
    "studio.cp13-v1.selection.1": "cp13",
}


def validate(name, items, previous):
    if not isinstance(items, list) or any(not isinstance(item, dict) for item in items):
        raise ValueError("Expected a list of records.")
    names = set()
    for item in items:
        if not isinstance(item.get("name"), str) or not item["name"].strip():
            raise ValueError("Missing record name.")
        if name == "drafts":
            if (not re.fullmatch(r"[A-Z][A-Z0-9._]{0,29}", item.get("id", ""))
                    or not item.get("definition") or not item.get("reason")):
                raise ValueError("Incomplete draft.")
            continue
        key = item["name"].strip().casefold()
        ids = item.get("ids")
        if (key in names or not isinstance(ids, list) or not ids or len(set(ids)) != len(ids)
                or not isinstance(item.get("filters"), dict)):
            raise ValueError("Check the selection name, filters and stream IDs.")
        names.add(key)
        if name == "catalog":
            groups = item.get("groups", [])
            if len(groups) != len(ids) or not set(groups) <= {0, 1, 2}:
                raise ValueError("Missing study group assignments.")
    if name == "drafts" and items[:len(previous)] != previous:
        raise ValueError("Draft history cannot be replaced.")


def library(root, data, write):
    root.mkdir(parents=True, exist_ok=True)
    with (root / ".lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        result = {}
        for key, name in COLLECTIONS.items():
            folder = root / name
            latest = max(folder.glob("*.json"), default=None)
            current = json.loads(latest.read_text()) if latest else dict(revision=0, items=[])
            if data.get("key") == key:
                if data.get("revision") != current["revision"]:
                    raise ValueError("Library changed. Reload before saving.")
                validate(name, data["items"], current["items"])
                current = dict(revision=current["revision"]+1, items=data["items"])
                folder.mkdir(exist_ok=True)
                write(folder / f"{current['revision']:010}.json", current)
            result[key] = current
        return result
