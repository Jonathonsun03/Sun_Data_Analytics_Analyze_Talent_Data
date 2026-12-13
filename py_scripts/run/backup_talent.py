"""Run the foreground talent backup from the analytics repository root."""

import argparse
import subprocess
import sys

from py_scripts.lib.talent_backup import run

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lakehouse-only", action="store_true",
                        help="Capture only the configured unified DuckDB lakehouse")
    args = parser.parse_args()
    try:
        run(lakehouse_only=args.lakehouse_only)
    except (OSError, RuntimeError, subprocess.SubprocessError) as error:
        sys.exit(f"Backup incomplete: {error}")
