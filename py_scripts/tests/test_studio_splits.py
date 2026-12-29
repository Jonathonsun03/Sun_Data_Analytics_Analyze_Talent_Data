"""Exercise blind routing with synthetic messages and no model calls."""

import json
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from py_scripts.lib.model_training import studio_review, studio_reports, studio_sample
from py_scripts.lib.model_training.studio_splits import catalog_roles, queue_manifest
from py_scripts.lib.model_training.studio_training import human_inventory


class SplitTest(unittest.TestCase):
    def test_reject_conflicting_and_reserved_streams(self):
        for groups in ([0, 2], [0, -1]):
            with self.assertRaises(ValueError):
                catalog_roles(dict(ids=["x", "x"], groups=groups))
        with self.assertRaises(ValueError):
            queue_manifest(dict(split="mixed"), [dict(role="test")], [0], [1])

    def test_frozen_counts_skip_test(self):
        with tempfile.TemporaryDirectory() as temp, patch.object(
            studio_sample, "frozen_path", return_value=Path(temp)
        ), patch("py_scripts.lib.model_training.source.require_study_allowed"):
            folder = Path(temp) / "private"
            folder.mkdir()
            rows = [dict(video_id=str(i), split=s) for i, s in enumerate(["train","validation","test"])]
            (folder / "examples.jsonl").write_text("\n".join(map(json.dumps, rows)))
            for split, expected in (("mixed", 2), ("validation", 1), ("train", 1)):
                config = dict(dataset=dict(source="cp13"), split=split)
                self.assertEqual(studio_sample.sample(config, count_only=True), expected)

    def test_mixed_lock_and_recheck(self):
        rubric = dict(code="X", definition="Test")
        groups = dict(a="train", b="validation", c="test")
        items = [dict(id=str(i), video=v, role=groups[v], speaker="speaker", text="chat",
                      context=[], streamer="name", timecode="0") for i, v in enumerate("ab"*5)]
        config = dict(name="Example", rubric=rubric, split="mixed", size=10, batches=1,
                      seed=13, window=8, repeat=20, dataset=dict(source="cp13", checksum="fake"))
        with tempfile.TemporaryDirectory() as temp, patch.object(
            studio_review, "processed_root", return_value=Path(temp)
        ), patch.object(studio_review, "sample", return_value=(items, [])), patch.object(
            studio_review, "frozen_rubric", return_value=rubric
        ), patch.object(studio_reports, "frozen_rubric", return_value=rubric), patch.object(
            studio_reports, "comparison", return_value=None
        ) as compare:
            state = studio_review.process(dict(action="create", config=config))

            def request(action, **args):
                return studio_review.process(dict(action=action, id=state["id"],
                                                  revision=state["revision"], **args))

            self.assertTrue(all("role" not in row and "video" not in row for row in state["rows"]))
            for i in range(len(state["answers"])):
                state = request("save", index=i, value="1", note="")
            self.assertFalse(request("report")["eligible"])
            for batch in range(len(state["edges"])):
                state = request("checkpoint", batch=batch)
            report = request("report")
            self.assertEqual(report["human"]["pairs"], 2)
            self.assertEqual(report["primary"], 10)
            self.assertEqual(report["bySplit"]["validation"]["n"], 5)
            self.assertEqual(set(compare.call_args.args[2]), set("13579"))
            child = request("recheck", count=2)
            self.assertFalse(child["comparable"])
            root = Path(temp) / "model_training/human_reviews/studio-v1"
            decisions, protected = human_inventory(root, rubric, "fake", groups)
            self.assertEqual({k[2] for k in decisions}, set("02468"))
            self.assertEqual(protected, {"b", "c"})
