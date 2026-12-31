"""Test the local workflow without real decisions, model evaluation or network access."""

import json
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from py_scripts.lib.model_training import studio_review as studio
from py_scripts.lib.model_training.studio_reports import locked_sample, comparison


class ReportsTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        root = Path(directory.name)
        rows = [dict(id=str(i), speaker="@p", streamer="Example", timecode="0",
                     text=str(i), context=[]) for i in range(20)]
        for mock in [patch.object(studio, "processed_root", return_value=root),
                     patch.object(studio, "sample", return_value=(rows, []))]:
            mock.start()
            self.addCleanup(mock.stop)
        config = dict(name="Practice", size=10, batches=2, repeat=0, seed=13, window=8,
                      rubric=dict(code="X", definition="Practice"), split="train")
        self.state = studio.process(dict(action="create", config=config))
        self.root = root

    def request(self, action, **data):
        return studio.process(dict(action=action, id=self.state["id"],
                                   revision=self.state["revision"], **data))

    def finish_first_batch(self):
        for i in range(10):
            self.state = self.request("save", index=i, value=str(i % 2), note="private")
        self.state = self.request("checkpoint", batch=0)

    @patch("py_scripts.lib.model_training.studio_review.frozen_rubric", return_value={})
    def test_recent_order_and_archive_preserve_progress(self, _rubric):
        self.finish_first_batch()
        original = self.state
        other = studio.process(dict(action="create", config=original["config"]))
        self.assertEqual(studio.process({"action":"list"})["studies"][0]["id"], other["id"])
        self.state = self.request("save", index=10, value="1", note="keep")
        self.assertEqual(studio.process({"action":"list"})["studies"][0]["id"], original["id"])
        before = self.state
        self.state = self.request("archive", archived=True)
        self.assertTrue(studio.process({"action":"list"})["studies"][0]["archived"])
        self.assertEqual(self.state["cursor"], before["cursor"])
        self.assertEqual(self.state["answers"], before["answers"])
        self.state = self.request("archive", archived=False)
        self.assertFalse(self.state["archived"])
        with self.assertRaises(ValueError):
            self.request("save", index=0, value="0", note="")

    def test_batch_lock_and_informational_target(self):
        with self.assertRaises(ValueError):
            self.request("checkpoint", batch=0)
        self.finish_first_batch()
        self.state = self.request("target", target=1, kappa=0.9)
        self.assertEqual(self.state["target"], 1)
        with self.assertRaises(ValueError):
            self.request("save", index=0, value="0", note="")
        self.state = self.request("save", index=10, value="1", note="")
        results = self.request("report")
        self.assertEqual(results["primary"], 10)
        self.assertEqual(results["batches"], [1])
        self.assertFalse(results["eligible"])

    def test_blind_recheck_is_independent(self):
        self.finish_first_batch()
        original = self.state
        self.state = self.request("recheck", count=10)
        self.assertNotIn("reference", self.state)
        self.assertEqual(self.state["answers"], [None]*10)
        self.assertEqual(self.request("report")["human"], {"pairs": 0})
        self.assertEqual(self.state["parent"], original["id"])
        with self.assertRaises(ValueError):
            self.request("checkpoint", batch=0)
        for i, row in enumerate(self.state["rows"]):
            self.state = self.request("save", index=i, value=str(int(row["text"])%2), note="")
        self.state = self.request("lock")
        self.assertEqual(self.request("report")["human"]["kappa"], 1)
        self.state = original
        self.assertEqual(self.request("open")["answers"], original["answers"])

    def test_repeats_are_not_additional_model_references(self):
        manifest = dict(order=[0,1,2,0], edges=[2,4])
        state = dict(locked=True, answers=[dict(value=v) for v in "1000"])
        self.assertEqual(locked_sample(state, manifest), ([0,1,2], [(0,3)], [1,2]))

    def test_cache_requires_exact_locked_labels(self):
        config = dict(dataset={"checksum":"test"})
        key = "cp13-round3-001-control"
        response = dict(machine=dict(n=1), run=key)
        with patch("py_scripts.lib.model_training.review_compare.compare_locked",
                   return_value=response) as compare:
            for _ in range(2):
                comparison(self.root, config, {"item": 0}, key, True, studio.write)
            compare.assert_called_once()
            self.assertIsNone(comparison(self.root, config, {"item": 1}, key, False, studio.write))

    def test_advisory_completion_and_stale_changes(self):
        self.finish_first_batch()
        settings = dict(mode="all", manual=True, reason="", kappa=.7, lines=100, positives=None)
        with self.assertRaises(ValueError):
            self.request("criteria", criteria=settings)
        settings["reason"] = "Deadline"
        saved = self.request("criteria", criteria=settings)
        with self.assertRaises(ValueError):
            self.request("criteria", criteria=settings)
        self.state = saved
        self.state = self.request("save", index=10, value="1", note="")
        report = self.request("report")
        self.assertEqual(report["criteria"], settings)
        self.assertEqual((report["primary"], report["positives"]), (10, 5))

    def test_versioned_library_prevents_lost_updates(self):
        key = "studio.stream-samples.1"
        item = dict(name="Example", filters={}, ids=["sample"], groups=[0])
        payload = dict(action="library", key=key, revision=0, items=[item])
        saved = studio.process(payload)[key]
        self.assertEqual(saved["revision"], 1)
        with self.assertRaises(ValueError):
            studio.process(payload)
        self.assertEqual(studio.process(dict(action="library"))[key], saved)
        self.assertEqual(studio.process(dict(payload, revision=1, items=[]))[key]["items"], [])

    @patch("py_scripts.lib.model_training.studio_reports.frozen_rubric")
    @patch("py_scripts.lib.model_training.studio_review.frozen_rubric")
    @patch("py_scripts.lib.model_training.review_compare.compare_locked")
    def test_failed_comparison_preserves_locks_and_can_retry(self, compare, rubric, published):
        config = dict(self.state["config"], split="validation",
                      dataset=dict(source="cp13", checksum="test"))
        rubric.return_value = published.return_value = config["rubric"]
        self.state = studio.process(dict(action="create", config=config))
        self.finish_first_batch()
        run = "cp13-round3-001-control"
        compare.side_effect = RuntimeError("Offline")
        with self.assertRaisesRegex(ValueError, "Decisions are safe"):
            self.request("report", run=run)
        self.assertTrue(self.request("open")["answers"][0]["locked"])
        compare.side_effect = None
        compare.return_value = dict(run=run, cutoff=.1, machine=dict(n=10, kappa=.4))
        self.assertEqual(len(self.request("report", run=run)["history"]), 1)
        self.assertEqual(compare.call_args.args[-1], [1]*10)
        self.assertEqual(len(self.request("report", run=run)["models"]), 1)
        self.assertEqual(compare.call_count, 2)

    @patch("py_scripts.lib.model_training.studio_reports.frozen_rubric")
    @patch("py_scripts.lib.model_training.studio_review.frozen_rubric")
    @patch("py_scripts.lib.model_training.review_compare.compare_locked")
    def test_latest_uses_verified_training_order(self, compare, rubric, published):
        config = dict(self.state["config"], split="validation",
                      dataset=dict(source="cp13", checksum="test"))
        rubric.return_value = published.return_value = config["rubric"]
        self.state = studio.process(dict(action="create", config=config))
        self.finish_first_batch()
        folder = self.root / "model_training/human_reviews/studio-v1" / self.state["id"]
        compare.side_effect = lambda digest, labels, run, cutoff, groups: dict(
            run=run, cutoff=.1, machine=dict(n=len(labels), kappa=.4))
        self.assertEqual(self.request("report", run="latest")["resolvedRun"], "cp13-round4-large-002")
        older, newer, pending = ["cp13-studio-bert-" + n*20 for n in "123"]
        for run in (newer, older):
            studio.write(folder / (run+".verified.json"), dict(run=run, settings={}))
        studio.write(folder / (pending+".inputs.json"), dict(run=pending))
        self.assertEqual(self.request("report", run="latest")["resolvedRun"], newer)
        self.request("report", run=older)
        self.assertEqual(self.request("report", run="latest")["resolvedRun"], newer)
        self.assertEqual([call.args[2] for call in compare.call_args_list],
                         ["cp13-round4-large-002", newer, older])

    def test_iteration_notes_are_study_and_comparison_specific(self):
        self.finish_first_batch()
        folder = self.root / "model_training/human_reviews/studio-v1" / self.state["id"]
        run = "cp13-round3-001-control"
        for key in ("a"*64, "b"*64):
            studio.write(folder / f"comparison-{key}.json", dict(
                run=run, sample=key, cutoff=.1, created="2026-12-29", machine=dict(n=10, kappa=.4)))
        original = {p:p.read_bytes() for p in folder.glob("*.json")}
        payload = dict(sample="a"*64, text="First observation", count=0)
        self.assertEqual(self.request("note", **payload)["notes"][0]["text"], payload["text"])
        with self.assertRaisesRegex(ValueError, "Notes changed"):
            self.request("note", **payload)
        for change in (dict(text=" "), dict(text="x"*4001), dict(sample="../review"), dict(sample="f"*64)):
            with self.assertRaises(ValueError):
                self.request("note", **dict(payload, count=1, **change))
        self.request("note", **dict(payload, count=1, text="Follow-up"))
        notes = {r["sample"]:r["notes"] for r in self.request("report")["history"]}
        self.assertEqual([n["text"] for n in notes["a"*64]], ["First observation", "Follow-up"])
        self.assertEqual(notes["b"*64], [])
        self.assertEqual(original, {p:p.read_bytes() for p in original})
        other = studio.process(dict(action="create", config=self.state["config"]))
        with self.assertRaisesRegex(ValueError, "unavailable"):
            studio.process(dict(action="note", id=other["id"], revision=0, **payload))

    def test_training_sources_and_split_isolation(self):
        from py_scripts.lib.model_training.studio_training import summarize

        groups = {"A": "train", "B": "validation", "C": "test", "D": "train"}
        decisions = {
            ("catalog", "A", "1"): {1}, ("catalog", "A", "2"): {0, 1},
            ("catalog", "B", "1"): {0}, ("catalog", "C", "1"): {1},
            ("catalog", "D", "1"): {0}, ("cp13", "A", "1"): {0},
        }
        result = summarize(groups, "catalog", decisions, {"D"}, {}, None)
        self.assertEqual(result["streams"], [2, 1, 1])
        self.assertEqual(result["human"], dict(yes=1, no=0))
        self.assertEqual(result["automated"], dict(yes=0, no=0))
        self.assertEqual((result["excluded"], result["conflicts"]), (1, 1))

    def test_training_inventory_excludes_validation_and_checks_rubric(self):
        from py_scripts.lib.model_training.studio_training import training_inventory

        self.finish_first_batch()
        config = self.state["config"]
        config["dataset"] = dict(name="Practice", source="cp13", checksum="abc")
        record = self.root / "model_training" / "human_reviews" / "studio-v1" / self.state["id"]
        studio.write(record / "review.json", self.state)
        page = record / "batch-0.json"
        studio.write(page, [dict(row, video="A") for row in json.loads(page.read_text())])
        data = ({"A":"train","B":"validation"}, {"A":20,"B":10}, {"A":{0:12,1:8}}, "abc")
        lib = {"studio.stream-samples.1":{"items":[]}, "studio.cp13-v1.selection.1":{"items":[]}}
        module = "py_scripts.lib.model_training.studio_training"
        with patch(module+".frozen_inventory", return_value=data), patch(module+".frozen_rubric", return_value=config["rubric"]):
            result = training_inventory(record.parent, config, lib)[0]
            self.assertEqual(result["human"], dict(yes=5, no=5))
            self.assertEqual(result["automated"], dict(yes=8, no=12))
            other = dict(config, rubric={"code":"Y"})
            result = training_inventory(record.parent, other, lib)[0]
            self.assertEqual(result["human"], dict(yes=0, no=0))
            self.assertEqual(result["automated"], dict(yes=0, no=0))
            config["split"] = "validation"
            studio.write(record / "review.json", self.state)
            self.assertEqual(training_inventory(record.parent, config, lib)[0]["human"], dict(yes=0, no=0))


class StreamIntervalTests(unittest.TestCase):
    def test_pairing_and_undefined_intervals(self):
        from py_scripts.lib.model_training.studio_reports import stream_interval
        self.assertEqual(stream_interval([0,1]*3, [0,1]*3, list("aabbcc")), [1,1])
        self.assertIsNone(stream_interval([1,1], [1,1], list("ab")))
        self.assertIsNone(stream_interval([0,1], [1,0], list("aa")))
