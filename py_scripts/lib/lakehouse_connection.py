"""Open a local lakehouse connection. Callers own transactions and cleanup."""

import logging
import re
import time
from pathlib import Path

_LOG = logging.getLogger(__name__)


def connect_lakehouse(database_path: Path | str, *, read_only: bool = True):
    """Retry brief file contention only while opening a read-only connection."""
    import duckdb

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
