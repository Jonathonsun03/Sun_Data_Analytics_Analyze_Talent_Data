"""Compare an isolated full Restic restore with capture evidence and current raw files."""

import argparse
from pathlib import Path

from py_scripts.lib.backup_evidence import verify_restore

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("destination", type=Path)
    verify_restore(parser.parse_args().destination.resolve(strict=True))
