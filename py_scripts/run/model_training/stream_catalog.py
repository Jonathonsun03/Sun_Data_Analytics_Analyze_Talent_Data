"""Print the read-only local Research Studio stream catalog as JSON."""

import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from py_scripts.lib.model_training.stream_catalog import stream_catalog


if __name__ == "__main__":
    print(json.dumps(stream_catalog(), default=str, allow_nan=False))
