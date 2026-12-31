"""Serve the local CP13 review desk."""

import argparse
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from py_scripts.lib.model_training.review_server import serve


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--port", type=int, default=8765)
    parser.add_argument("--reviewer", default="local")
    args = parser.parse_args()
    if not re.fullmatch(r"[a-zA-Z0-9_-]{1,48}", args.reviewer):
        parser.error("Use a short reviewer ID with letters, digits, underscores or hyphens")
    serve(args.reviewer, args.port)
