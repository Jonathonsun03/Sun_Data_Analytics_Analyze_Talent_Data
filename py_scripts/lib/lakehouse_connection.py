"""Open a local lakehouse connection. Callers own transactions and cleanup."""

import logging
import os
import re
import time
from pathlib import Path

_LOG = logging.getLogger(__name__)


def connect_postgres(*, read_only: bool = True):
    """Connect to the local peer-authenticated service. Never open a file on failure."""
    if not isinstance(read_only, bool):
        raise ValueError("Expected a boolean access mode")
    import psycopg

    return psycopg.connect(
        host="/var/run/postgresql",
        port=5432,
        dbname="talent_lakehouse",
        user="sda_reader" if read_only else "sda_writer",
        requirepeer="postgres",
        connect_timeout=5,
        options="-c default_transaction_read_only=on" if read_only else "",
    )


def connect_lakehouse(database_path: Path | str, *, read_only: bool = True):
    """Retry brief file contention only while opening a read-only connection."""
    import duckdb

    pilot = os.getenv("SDA_QUACK_PILOT_DB")
    if pilot:
        if str(database_path) != pilot or Path(pilot).name != "pilot.duckdb":
            raise ValueError("Unexpected database in isolated Quack pilot")
        return _connect_pilot(read_only)

    for delay in (0.1, 0.2, 0.4, 0):
        try:
            return duckdb.connect(str(database_path), read_only=read_only)
        except duckdb.IOException as error:
            if not read_only or "conflicting lock" not in str(error).lower():
                raise
            owner = re.search(r"PID [0-9]+", str(error))
            _LOG.warning("DuckDB reader blocked by %s", owner[0] if owner else "unknown holder")
            if not delay:
                raise
            time.sleep(delay)


def _connect_pilot(read_only):
    import duckdb

    if not isinstance(read_only, bool):
        raise ValueError("Expected a boolean pilot access mode")
    port = int(os.environ["QPORT"])
    token = os.environ["QREADER" if read_only else "QWRITER"]
    if len(token) != 48 or not all(c in "0123456789abcdef" for c in token):
        raise ValueError("Invalid pilot token")
    client = duckdb.connect(":memory:")
    try:
        client.execute("LOAD '" + os.environ["QEXT"].replace("'", "''") + "'")
        try:
            client.execute(f"ATTACH 'quack:127.0.0.1:{port}' AS remote (TOKEN '{token}')")
        except duckdb.Error:
            raise RuntimeError("Could not attach the pilot database") from None
        client.execute("CONNECT remote")
        if read_only:
            client.execute("BEGIN TRANSACTION READ ONLY")
        return client
    except BaseException:
        client.close()
        raise
