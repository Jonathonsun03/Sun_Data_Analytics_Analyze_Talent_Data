"""Fixed Research Studio hardware actions for the local operator."""

import argparse
import json

from py_scripts.lib.model_training.nlp_startup import wake_nlp_host
from py_scripts.lib.nlp_status import status
from py_scripts.lib.utils.env import load_repo_env


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("action", choices=("status", "wake"))
    args = parser.parse_args()
    load_repo_env()
    if args.action == "wake":
        wake_nlp_host(timeout=5)
        print(json.dumps({"sent": True}))
    else:
        print(json.dumps(status()))


if __name__ == "__main__":
    main()
