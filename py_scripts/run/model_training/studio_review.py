"""Handle one JSON request from the local Studio preview over stdin."""

import json
import os
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from py_scripts.lib.model_training.studio_review import process
from py_scripts.lib.model_training.studio_storage import check_storage


if __name__ == "__main__":
    if sys.argv[1:] == ["--check-storage"]:
        print(json.dumps(check_storage(verify_db=True)))
        sys.exit(0)
    if os.environ.get("STUDIO_CHECK_STORAGE") == "1":
        check_storage()
    if len(sys.argv) == 4 and sys.argv[1] == "--job":
        from py_scripts.lib.model_training.studio_jobs import execute
        from py_scripts.lib.model_training.studio_review import write

        execute(sys.argv[2], int(sys.argv[3]), process, write)
        sys.exit(0)
    if sys.argv[1:] == ["--import-local-cp13"]:
        from py_scripts.lib.model_training.studio_import import import_local

        print(json.dumps(import_local()))
        sys.exit(0)
    try:
        print(json.dumps(process(json.load(sys.stdin)), allow_nan=False))
    except ValueError as error:
        print(json.dumps({"error": str(error)}))
