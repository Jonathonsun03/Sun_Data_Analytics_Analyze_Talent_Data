"""Run the foreground talent backup from the analytics repository root."""

import argparse
import subprocess
import sys

from py_scripts.lib.talent_backup import run

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--postgres-check", action="store_true",
                      help="Back up PostgreSQL and verify an isolated restore from Restic")
    mode.add_argument("--lakehouse-only", action="store_true",
                        help="Capture only the configured unified DuckDB lakehouse")
    args = parser.parse_args()
    try:
        run(lakehouse_only=args.lakehouse_only, postgres_check=args.postgres_check)
    except (OSError, RuntimeError, subprocess.SubprocessError) as error:
        sys.exit(f"Backup incomplete: {error}")
