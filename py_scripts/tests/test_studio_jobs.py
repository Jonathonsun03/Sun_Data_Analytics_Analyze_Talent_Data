"""Exercise background state transitions without contacting the NLP host."""

import os
import tempfile
import unittest
from pathlib import Path
from unittest.mock import Mock, patch

from py_scripts.lib.model_training import studio_jobs as jobs
from py_scripts.lib.model_training.studio_review import write


class StudioJobsTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.state = dict(id="a"*32, revision=3, config=dict(name="Practice", split="validation",
                          dataset=dict(source="cp13"), rubric=dict(code="CP13")))
        self.payload = dict(revision=3, confirm=jobs.RUN_ID)
        for mock in (patch.object(jobs, "folder", return_value=Path(temp.name)),
                     patch("py_scripts.lib.model_training.studio_baseline.frozen_rubric",
                           return_value=self.state["config"]["rubric"])):
            mock.start()
            self.addCleanup(mock.stop)

    def enqueue(self):
        def spawn(*args, pass_fds, **kwargs):
            self.fd = os.dup(pass_fds[0])
        with patch.object(jobs.subprocess, "Popen", side_effect=spawn):
            return jobs.submit(self.state, self.payload, write)["jobs"][0]["key"]

    def test_verified_job_and_duplicate(self):
        key = self.enqueue()
        try:
            self.assertEqual(jobs.recent_jobs(write)["jobs"][0]["status"], "queued")
            with self.assertRaisesRegex(ValueError, "active"):
                self.enqueue()
            model = dict(variant=jobs.RUN_ID, machine=dict(n=12, kappa=.4))
            process = Mock(side_effect=[{}, dict(models=[model])])
            jobs.execute(key, self.fd, process, write)
            self.assertEqual([c.args[0]["action"] for c in process.call_args_list], ["baseline","report"])
            self.assertTrue(process.call_args_list[-1].kwargs["job_report"])
            self.assertTrue(all(c.args[0]["revision"] == 3 for c in process.call_args_list))
        finally:
            os.close(self.fd)
        result = jobs.recent_jobs(write)["jobs"][0]
        self.assertEqual((result["status"], result["lines"], len(result["events"])), ("completed", 12, 4))

    def test_interrupted_does_not_restart(self):
        self.enqueue()
        os.close(self.fd)
        self.assertEqual(jobs.recent_jobs(write)["jobs"][0]["status"], "interrupted")

    def test_stale_confirmation_and_changed_study(self):
        with self.assertRaises(ValueError):
            jobs.submit(self.state, dict(self.payload, revision=2), write)
        key = self.enqueue()
        try:
            jobs.execute(key, self.fd, Mock(side_effect=[{}, ValueError("Study changed")]), write)
        finally:
            os.close(self.fd)
        result = jobs.recent_jobs(write)["jobs"][0]
        self.assertEqual(result["status"], "failed")
        self.assertEqual(result["events"][-1]["message"], "Study changed")
