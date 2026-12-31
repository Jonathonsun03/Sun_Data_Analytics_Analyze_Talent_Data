"""Exercise sampling, repeat scheduling and locking with isolated review data."""

import tempfile
import unittest
from collections import Counter
from pathlib import Path
from unittest.mock import patch

from py_scripts.lib.model_training import studio_review as studio
from py_scripts.lib.model_training.studio_reliability import agreement, schedule
from py_scripts.lib.model_training.studio_sample import requested_count, sample


class StudioTests(unittest.TestCase):
    def test_spacing_and_rounding(self):
        for n in (10, 15, 25, 30, 99, 500):
            for rate in (0, 1, 10, 25):
                order = schedule(n, rate, 13)
                self.assertEqual(order, schedule(n, rate, 13))
                self.assertEqual(list(dict.fromkeys(order)), list(range(n)))
                self.assertLessEqual(max(Counter(order).values()), 2)
                for i, key in enumerate(order):
                    if i != order.index(key):
                        self.assertGreater(i - order.index(key), min(10, n // 2))
        self.assertEqual(len(schedule(25, 10, 1)), 28)

    def test_partial_final_batch(self):
        config = dict(size=30, batches=232)
        self.assertEqual(requested_count(config, 6939), 6939)
        self.assertEqual(requested_count(dict(config, batches=5), 6939), 150)
        with self.assertRaises(ValueError):
            requested_count(dict(config, batches=233), 6939)
        with self.assertRaises(ValueError):
            requested_count(config, 6930)
        self.assertEqual(schedule(1, 10, 13), [0])
        for rate in (0, 10):
            order = schedule(6939, rate, 13)
            edges = studio.batch_edges(order, 30)
            self.assertEqual(len(edges), 232)
            self.assertEqual(len(set(order[edges[-2]:]) - set(order[:edges[-2]])), 9)

    def test_agreement(self):
        def score(values):
            return agreement([0, 1, 0, 1], [{"value": x} for x in values])
        self.assertEqual(score("0101")["kappa"], 1)
        self.assertEqual(score("0110")["kappa"], -1)
        self.assertIsNone(score("1111")["kappa"])
        self.assertEqual(score("0100")["observed"], 0.5)

    def test_test_split_unavailable(self):
        with self.assertRaises(ValueError):
            sample(dict(dataset={}, split="test", size=10, batches=1, seed=0))

    def test_imported_lock(self):
        state = dict(locked=False, revision=0, answers=[dict(value="1", locked=True), None])
        decision = dict(action="save", revision=0, value="0", note="")
        with self.assertRaises(ValueError):
            studio.change(state, dict(decision, index=0))
        studio.change(state, dict(decision, index=1))
        self.assertEqual(state["answers"][0]["value"], "1")

    def test_resume_and_lock(self):
        items = [dict(streamer="Channel", text=str(i), timecode="00:01", speaker="@a",
                      context=[{"source": "subtitle"}] * 12) for i in range(10)]
        config = dict(size=10, batches=1, repeat=10, seed=13, window=8, name="Practice",
                      rubric={"definition": "Rule"})
        with tempfile.TemporaryDirectory() as root, patch.object(studio, "processed_root", return_value=Path(root)), \
                patch.object(studio, "sample", return_value=(items, [])):
            state = studio.process(dict(action="create", config=config))
            self.assertNotIn("results", state)
            self.assertNotIn("order", state)
            self.assertEqual(len(state["rows"][0]["context"]), 8)
            key = state["id"]
            decision = dict(action="save", id=key, index=0, revision=0, value="?", note="unsure")
            studio.process(decision)
            with self.assertRaises(ValueError):
                studio.process(decision)
            self.assertEqual(studio.process(dict(action="open", id=key))["answers"][0]["note"], "unsure")
            with self.assertRaises(ValueError):
                studio.process(dict(action="lock", id=key, revision=1))
            for i in range(11):
                studio.process(dict(decision, index=i, value="0", revision=i+1))
            stale = dict(action="report", id=key, revision=0, job_report=True)
            with self.assertRaisesRegex(ValueError, "Study changed"):
                studio.process(stale)
            with patch.object(studio, "study_report", return_value={}) as report:
                self.assertEqual(studio.process(stale, job_report=True)["comparison_revision"], 12)
                self.assertEqual(report.call_args.args[-1]["revision"], 12)
            locked = studio.process(dict(action="lock", id=key, revision=12))
            self.assertEqual(locked["results"]["pairs"], 1)
            with self.assertRaises(ValueError):
                studio.process(dict(decision, revision=13))
