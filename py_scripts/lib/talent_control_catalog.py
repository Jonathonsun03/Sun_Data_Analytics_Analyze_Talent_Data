"""Read canonical identities for lifecycle administration; never writes the catalog."""

import re

from py_scripts.lib.lakehouse_connection import connect_lakehouse, connect_postgres
from py_scripts.lib.talent_lifecycle.policy import CODE_PATTERN


def read_catalog(database_path=None, *, backend="duckdb"):
    """Read canonical identities from exactly one explicitly selected source."""
    if backend == "postgresql" and database_path is None:
        source = connect_postgres()
    elif backend == "duckdb" and database_path is not None:
        source = connect_lakehouse(database_path)
    else:
        raise ValueError("Supply a DuckDB path or select PostgreSQL without a path")

    with source as connection:
        if backend == "postgresql":
            connection.execute("SET TRANSACTION ISOLATION LEVEL REPEATABLE READ")
        talents = connection.execute(
            "SELECT talent_code, talent_name FROM catalog.talents ORDER BY talent_code"
        ).fetchall()
        channels = connection.execute(
            "SELECT talent_code, channel_id, channel_name FROM catalog.channels"
        ).fetchall()
        aliases = connection.execute(
            "SELECT talent_code, alias FROM catalog.talent_aliases"
        ).fetchall()
    catalog = {}
    for code, name in talents:
        if not isinstance(code, str) or not CODE_PATTERN.fullmatch(code) or code in catalog:
            raise RuntimeError("Invalid or duplicate canonical talent identity")
        catalog[code] = {"talent_code": code, "display_name": name,
                         "channel_ids": [], "aliases": [name]}
    if not catalog:
        raise RuntimeError("Canonical talent catalog is empty")
    for code, channel_id, name in channels:
        if code in catalog:
            catalog[code]["channel_ids"].append(channel_id)
            catalog[code]["aliases"].append(name)
    for code, alias in aliases:
        if code in catalog:
            catalog[code]["aliases"].append(alias)
    for talent in catalog.values():
        names = [name for name in talent["aliases"] if isinstance(name, str) and name]
        talent["aliases"] = sorted(set(names + [re.sub(r'[<>:"/\\|?*]', "_", name) for name in names]))
        talent["channel_ids"] = sorted(set(talent["channel_ids"]))
    return catalog
