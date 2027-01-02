"""Local CT104 dashboard lock holder. Never reachable as a wire operation."""
from pathlib import Path
import sys

from py_scripts.lib.subtitle_exchange.control import hold


if __name__ == "__main__":
    hold(Path(sys.argv[1]), Path(sys.argv[2]))
