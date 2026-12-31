"""Check the host's existing Studio storage without creating directories."""

import os
import re
from pathlib import Path

from py_scripts.lib.utils.paths import default_talent_root, processed_root, unified_database_path


def mounted(path):
    """Include bind mounts inside Linux containers, even on the same device."""
    info = Path("/proc/self/mountinfo")
    if not info.is_file():
        return path.is_mount()
    with info.open() as lines:
        for line in lines:
            target = re.sub(r"\\([0-7]{3})", lambda m: chr(int(m[1], 8)), line.split()[4])
            if target == str(path):
                return True
    return False


def check_storage(*, verify_db=False):
    raw = default_talent_root().resolve()
    processed = processed_root().resolve()
    database = unified_database_path().resolve()
    reviews = (processed / "model_training/human_reviews").resolve()
    expected = os.environ.get("STUDIO_DATA_MOUNT")
    if expected:
        mount = Path(expected).resolve()
        if mount == Path("/") or not mounted(mount):
            raise ValueError(f"Studio storage is not mounted at {mount}")
        for path in (raw, processed, database, reviews):
            if not path.is_relative_to(mount):
                raise ValueError(f"Studio path outside the configured mount: {path}")
    if not raw.is_dir() or not os.access(raw, os.R_OK | os.X_OK):
        raise ValueError(f"Talent data unavailable: {raw}")
    if not database.is_file() or not os.access(database, os.R_OK):
        raise ValueError(f"Lakehouse unavailable: {database}")
    if not processed.is_dir() or processed.is_relative_to(raw):
        raise ValueError(f"Expected existing processed storage outside raw data: {processed}")
    study = os.environ.get("STUDIO_VERIFY_STUDY")
    if study:
        if not re.fullmatch("[0-9a-f]{32}", study):
            raise ValueError("Invalid STUDIO_VERIFY_STUDY")
        directory = reviews / "studio-v1" / study
        for name in ("review.json", "sample.json"):
            if not (directory / name).is_file():
                raise ValueError(f"Expected saved study unavailable at {directory}")
        if not os.access(directory, os.W_OK | os.X_OK):
            raise ValueError(f"Study directory is not writable: {directory}")
    target = reviews if reviews.exists() else processed
    if not os.access(target, os.W_OK | os.X_OK):
        raise ValueError(f"Studio storage is not writable: {target}")
    if verify_db:
        from py_scripts.lib.lakehouse_connection import connect_lakehouse

        with connect_lakehouse(database, read_only=True) as con:
            con.execute("SELECT video_id FROM catalog.videos LIMIT 0")
    return dict(raw=str(raw), database=str(database), processed=str(processed), study=study)
