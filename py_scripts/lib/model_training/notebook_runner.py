"""Call the maintained CP13 runner from an interactive notebook."""

import json
import os
import shlex
import subprocess

from py_scripts.lib.utils.repo_paths import find_repo_root


class CP13Runner:
    """Dispatch commands and reuse finished experiments by run ID."""

    def __init__(self, repo, study):
        self.repo = find_repo_root(repo)
        self.checkout = os.environ.get(
            "CP13_TROUBLESHOOTING_CHECKOUT_IN_CT106", "/opt/sun-data-analytics-cp13-troubleshooting",
        )
        self.env = {**os.environ, "QUALITATIVE_NLP_CODE_ROOT": self.checkout}
        self.command = [
            str(self.repo / ".venv/bin/python"), "py_scripts/run/model_training/cp13.py", "--study", study,
        ]

    def __call__(self, *args):
        command = [*self.command, *args]
        print(shlex.join(command), flush=True)
        result = subprocess.run(command, cwd=self.repo, env=self.env, text=True, capture_output=True)
        if result.returncode:
            raise RuntimeError(result.stderr.strip() or result.stdout.strip())
        return json.loads(result.stdout)

    def completed_result(self, run_id):
        try:
            return self("results", "--model-run", run_id)
        except RuntimeError as error:
            message = str(error)
            # A missing manifest is how the worker reports an unpublished run.
            if "[Errno 2] No such file or directory" in message and f"/{run_id}/manifest.json'" in message:
                return None
            raise

    def require_completed(self, run_id, previous_step):
        result = self.completed_result(run_id)
        if result is None:
            raise RuntimeError(f"{run_id} has no saved result yet. Finish {previous_step} first.")
        return result

    def require_gpu_worker(self, action):
        ready = self("check-nlp")
        if action not in ready.get("diagnostics", ()):
            raise RuntimeError(f"The CT 106 checkout at {self.checkout} is missing {action!r}.")
        if not ready["cuda"]:
            raise RuntimeError("CT 106 CUDA is unavailable.")
        return ready

    def run_or_load(self, action, run_id, *options):
        result = self.completed_result(run_id)
        if result is not None:
            print(f"Loaded completed run {run_id}.")
            return result
        self.require_gpu_worker(action)
        print(f"Starting {run_id} on CT 106. This cell returns when the run finishes.", flush=True)
        return self(action, "--model-run", run_id, *options)
