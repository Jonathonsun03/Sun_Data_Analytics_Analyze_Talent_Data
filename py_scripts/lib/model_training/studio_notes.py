"""Append observations to a study's saved comparison without changing the result."""

import json
import re
from datetime import datetime, timezone


def read_notes(directory):
    path = directory / "iteration-notes.json"
    return json.loads(path.read_text()) if path.exists() else {}


def append_note(directory, state, data, write):
    """Called under the study lock. Reject stale drafts and unknown result IDs."""
    sample = data.get("sample")
    text = data.get("text")
    if state.get("parent") or data.get("revision") != state["revision"]:
        raise ValueError("Study changed. Copy your draft and reopen the original study.")
    if not isinstance(sample, str) or not re.fullmatch("[0-9a-f]{64}", sample):
        raise ValueError("Choose a saved comparison.")
    result = directory / f"comparison-{sample}.json"
    if not result.is_file() or json.loads(result.read_text()).get("sample") != sample:
        raise ValueError("This comparison is unavailable in the open study.")
    if not isinstance(text, str) or not text.strip() or len(text) > 4000:
        raise ValueError("Enter a note of up to 4,000 characters.")
    notes = read_notes(directory)
    entries = notes.setdefault(sample, [])
    if type(data.get("count")) is not int or data["count"] != len(entries):
        raise ValueError("Notes changed. Copy your draft and reopen the study to see the latest notes.")
    entries.append(dict(created=datetime.now(timezone.utc).isoformat(), text=text.strip()))
    write(directory / "iteration-notes.json", notes)
    return dict(notes=entries)
