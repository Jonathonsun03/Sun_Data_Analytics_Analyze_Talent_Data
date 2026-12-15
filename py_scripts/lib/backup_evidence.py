"""Capture non-content evidence for isolated lakehouse recovery checks."""


def evidence(connection):
    result = {}
    for table, column in [
        ("catalog.videos", "published_at"),
        ("ops.pipeline_runs", "started_at"),
        ("qualitative.coding", "created_at"),
        ("text.chat_messages", None),
        ("text.subtitle_units", None),
    ]:
        schema = connection.execute(f"DESCRIBE {table}").fetchall()
        latest = f", max({column})" if column else ""
        record = connection.execute(f"SELECT count(*){latest} FROM {table}").fetchone()
        result[table] = {"columns": [list(row[:2]) for row in schema],
                         "values": [str(value) for value in record]}
    return result


def raw_inventory(root):
    """Include failure logs and quarantined files alongside originals."""
    import hashlib

    files = {}
    for talent in sorted(root.iterdir()):
        for source in ("raw_data", "Chat/Original", "Subtitles/Original"):
            for path in sorted((talent / source).rglob("*")):
                if path.is_file():
                    with path.open("rb") as stream:
                        files[path.relative_to(root)] = hashlib.file_digest(stream, "sha256").hexdigest()
    if not files:
        raise RuntimeError("No raw source files found")
    return files


def verify_restore(destination):
    import json
    from collections import Counter

    from py_scripts.lib.lakehouse_connection import connect_lakehouse
    from py_scripts.lib.utils.paths import default_talent_root
    from py_scripts.lib.postgres_backup import verify_full_postgres

    root = default_talent_root().resolve(strict=True)
    restored = destination / root.relative_to("/")
    if restored.resolve() == root or not restored.is_dir():
        raise RuntimeError("Expected isolated full restore with raw files")
    manifests = list(destination.rglob("talent_lakehouse.evidence.json"))
    if len(manifests) != 1:
        raise RuntimeError("Expected one lakehouse evidence file")
    manifest = manifests[0]
    expected = json.loads(manifest.read_text())
    verify_full_postgres(restored.parent / "Processed", expected)
    db = manifest.with_name("talent_lakehouse.duckdb")
    with connect_lakehouse(db, read_only=True) as connection:
        actual = evidence(connection)
    if actual != expected:
        raise RuntimeError("Restored database differs from capture evidence")
    for table, item in actual.items():
        print(table, len(item["columns"]), *item["values"], flush=True)
    recovered = raw_inventory(restored)
    current = raw_inventory(root)
    if current != recovered:
        missing = len(current.keys() - recovered.keys())
        extra = len(recovered.keys() - current.keys())
        changed = sum(current[k] != recovered[k] for k in current.keys() & recovered.keys())
        raise RuntimeError(f"Raw drift: {missing} missing, {extra} extra, {changed} changed")
    counts = Counter((key.parts[0], key.parts[1]) for key in current)
    for name in sorted({key.parts[0] for key in current}):
        print(name, *(counts[name, source] for source in ("raw_data", "Chat", "Subtitles")))
    print(len(current), "raw SHA-256 matches")
