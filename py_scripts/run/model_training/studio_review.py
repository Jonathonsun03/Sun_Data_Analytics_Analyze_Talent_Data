"""Handle one JSON request from the local Studio preview over stdin."""

import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from py_scripts.lib.model_training.studio_review import process

if __name__ == "__main__":
    if sys.argv[1:] == ["--import-local-cp13"]:
        from py_scripts.lib.model_training.studio_import import import_local

        print(json.dumps(import_local()))
        sys.exit(0)
    try:
        print(json.dumps(process(json.load(sys.stdin)), allow_nan=False))
    except ValueError as error:
        print(json.dumps({"error": str(error)}))
