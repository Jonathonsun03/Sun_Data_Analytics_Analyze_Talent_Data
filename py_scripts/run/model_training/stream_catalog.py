"""Print the read-only local Research Studio stream catalog as JSON."""

import json
import os
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from py_scripts.lib.model_training.stream_catalog import stream_catalog
from py_scripts.lib.model_training.studio_storage import check_storage


if __name__ == "__main__":
    if os.environ.get("STUDIO_CHECK_STORAGE") == "1":
        check_storage()
    print(json.dumps(stream_catalog(), default=str, allow_nan=False))
