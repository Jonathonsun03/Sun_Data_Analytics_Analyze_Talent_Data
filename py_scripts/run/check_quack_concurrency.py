"""Run from the repository root with python -m py_scripts.run.check_quack_concurrency."""

import argparse
from pathlib import Path

from py_scripts.lib.quack_pilot import demo_files, demo_service
from py_scripts.lib.quack_recovery import verify_recovery
from py_scripts.lib.quack_checks import verify_service


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--extension", type=Path, required=True)
    parser.add_argument("--port", type=int, default=19495)
    args = parser.parse_args()
    with demo_files() as db:
        with demo_service(args.extension, args.port, db) as (owner, settings, db):
            verify_service(owner, settings, db)
        verify_recovery(args.extension, args.port, db)
    print("Pilot completed. Service stopped and disposable database removed.")


if __name__ == "__main__":
    main()
