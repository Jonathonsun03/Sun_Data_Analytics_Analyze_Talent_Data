"""Validate training dispatch without running a model."""

import json
import unittest
from unittest.mock import patch


class BaselineTest(unittest.TestCase):
    def setUp(self):
        self.state = dict(revision=3, config=dict(rubric={"code":"CP13"}, split="train"))

    @patch("py_scripts.lib.model_training.studio_baseline.worker_command")
    def test_baseline_rejects_wrong_study_or_unconfirmed_request(self, command):
        from py_scripts.lib.model_training.studio_baseline import RUN_ID, run_baseline

        config = dict(self.state["config"], split="validation",
                      dataset=dict(source="cp13", checksum="test"))
        state = dict(self.state, config=config)
        request = dict(confirm=RUN_ID, revision=state["revision"])
        with patch("py_scripts.lib.model_training.studio_baseline.frozen_rubric", return_value=config["rubric"]):
            with self.assertRaises(ValueError):
                run_baseline(self.state, request)
            for item, payload in [
                (state, dict(request, confirm="other")), (state, dict(request, revision=-1)),
                (dict(state, parent="previous"), request),
                (dict(state, config=dict(config, dataset={"source":"catalog"})), request),
                (dict(state, config=dict(config, dataset={"source":"cp13", "ids":["subset"]})), request),
                (dict(state, config=dict(config, rubric={"code":"Y"})), request),
            ]:
                with self.assertRaises(ValueError):
                    run_baseline(item, payload)
        command.assert_not_called()

    def test_baseline_sends_fixed_inputs_and_requires_verified_result(self):
        from py_scripts.lib.model_training import studio_baseline as baseline

        config = dict(self.state["config"], split="validation", dataset=dict(source="cp13", checksum="test"))
        state = dict(self.state, config=config)
        request = dict(confirm=baseline.RUN_ID, revision=state["revision"], extra="ignore me")
        with (
            patch.object(baseline, "frozen_rubric", return_value=config["rubric"]),
            patch.object(baseline, "require_study_allowed"),
            patch.object(baseline, "study_fingerprint", return_value="test"),
            patch.object(baseline, "worker_command", return_value=["ssh"]) as command,
            patch.object(baseline.subprocess, "run") as run,
        ):
            run.return_value.stdout = json.dumps(dict(run=baseline.RUN_ID, metrics={"reload_verified":False}))
            with self.assertRaises(ValueError):
                baseline.run_baseline(state, request)
            self.assertTrue(command.call_args.kwargs["verify_store"])
            self.assertEqual(command.call_args.args[0][:2], [baseline.RUN_ID, "test"])
            self.assertNotIn("ignore me", str(command.call_args))
            run.return_value.stdout = json.dumps(dict(run=baseline.RUN_ID, metrics={"reload_verified":True}))
            self.assertEqual(baseline.run_baseline(state, request)["run"], baseline.RUN_ID)
