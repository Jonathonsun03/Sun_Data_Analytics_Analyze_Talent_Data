"""Read only per-stream metadata for the local qualitative selection preview."""

import json

from py_scripts.lib.lakehouse_connection import connect_lakehouse
from py_scripts.lib.talent_lifecycle.policy import allowed, require_allowed
from py_scripts.lib.utils.env import load_repo_env
from py_scripts.lib.utils.paths import unified_database_path
from py_scripts.lib.utils.sql_queries import load_sql_query


def stream_catalog():
    load_repo_env()
    query = load_sql_query("unified_db", "qualitative", "stream_selection.sql")
    with connect_lakehouse(unified_database_path()) as con:
        con.execute("SET threads = 4")
        con.execute("SET TimeZone = 'UTC'")
        identities = con.execute(
            "SELECT DISTINCT talent_code, channel_id FROM catalog.videos WHERE content_type = 'live'"
        ).fetchall()
        blocked = {code for code, channel in identities if not allowed(code, channel)}
        codes = sorted({code for code, _ in identities if code} - blocked)
        result = con.execute(query, [codes])
        fields = [col[0] for col in result.description]
        records = [dict(zip(fields, row)) for row in result.fetchall()]
    for code, channel in identities:
        if code in codes:
            require_allowed(code, channel)
    if len({r["id"] for r in records}) != len(records):
        raise ValueError("Expected unique video IDs")
    for row in records:
        row["amounts"] = json.loads(row["amounts"] or "{}")
    return {"version": 1, "streams": records}
