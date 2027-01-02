"""Run the CT104 restricted subtitle-v1 receiver from the analysis repository."""
import sys
from py_scripts.lib.subtitle_exchange.server import main

if __name__ == "__main__":
    try:
        main()
    except Exception as exc:
        print("Subtitle exchange deferred:", type(exc).__name__, file=sys.stderr)
        raise SystemExit(1)
