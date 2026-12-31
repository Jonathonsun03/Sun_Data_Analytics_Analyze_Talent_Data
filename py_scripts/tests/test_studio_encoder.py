"""Check Studio training routing, data isolation and remote protocol without model execution."""

import json
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import pandas as pd

from py_scripts.lib.model_training import studio_encoder as encoder
from py_scripts.lib.model_training.studio_encoder_worker import encoder_rows
from py_scripts.lib.model_training.studio_review import write


class EncoderTest(unittest.TestCase):
    def setUp(self):
        self.raw = dict(base="ModernBERT-base", context="4", batchSize="1", source="human",
                        rate="0.00002", epochs="2", seed="13", length="512", speaker="Enabled",
                        weight="Balanced", threshold="Calibrate κ on validation", stop="Disabled")
        self.state = dict(revision=1, config=dict(rubric={}, split="mixed",
                          dataset=dict(source="cp13", checksum="digest")))

    @patch.object(encoder, "frozen_rubric", return_value={})
    def test_limits(self, _rubric):
        data = dict(confirm=encoder.CONFIRM, revision=1, settings=self.raw)
        result = encoder.settings_for(self.state, data)
        self.assertEqual(result["rate"], 2e-5)
        self.assertIsNone(result["cutoff"])
        for key, value in (("context","8"), ("rate","nan"), ("batchSize","16"), ("epochs","11"),
                           ("base","/tmp"), ("source","unknown"), ("length","8192")):
            with self.assertRaises(ValueError):
                encoder.settings_for(self.state, dict(data, settings=dict(self.raw, **{key:value})))

    def test_combined_replaces_only_training_labels(self):
        rows = pd.DataFrame([dict(item_id=str(i), video_id=split, split=split, archived_label=i%2)
                             for i,split in enumerate(["train"]*4+["validation"]*2+["test"])])
        request = dict(settings=dict(self.raw, source="combined", speaker="Disabled"), labels={"0":1})
        train, valid = encoder_rows(rows, request)
        self.assertEqual(train.archived_label.tolist(), [1,1,0,1])
        self.assertEqual(valid.archived_label.tolist(), [0,1])
        for key in ("4","6"):
            with self.assertRaises(ValueError):
                encoder_rows(rows, dict(request, labels={key:1}))

    def test_human_labels_and_reserved_exclusion(self):
        rows = pd.DataFrame([dict(item_id=str(i), video_id=split, split=split, archived_label=i%2,
                                  target=dict(speaker="A", text="Hi"), context=[])
                             for i,split in enumerate(["train","train","validation","validation","test"])])
        request = dict(settings=self.raw, labels={"0":1, "1":0})
        train, valid = encoder_rows(rows, request)
        self.assertEqual(train.archived_label.tolist(), [1,0])
        self.assertEqual(train.target_text.tolist(), ["A: Hi"]*2)
        self.assertEqual(valid.item_id.tolist(), ["2","3"])
        request["labels"]["4"] = 1
        with self.assertRaises(ValueError):
            encoder_rows(rows, request)

    @patch.object(encoder, "worker_command", return_value=["ssh"])
    @patch.object(encoder.subprocess, "Popen")
    @patch.object(encoder, "ensure_nlp_ready")
    def test_remote_protocol(self, ready, popen, command):
        run = "cp13-studio-bert-"+"1"*20
        job = dict(run=run, settings=dict(epochs=2))
        child = popen.return_value.__enter__.return_value
        child.wait.return_value = 0
        progress = []
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            write(folder/(run+".inputs.json"), job)
            receipt = folder/(run+".verified.json")
            ready.side_effect = RuntimeError("unreachable")
            with self.assertRaisesRegex(ValueError, "Training did not start"):
                encoder.train(folder, job, progress.append, write)
            popen.assert_not_called()
            ready.assert_called_once_with([], encoder.PVE_NODE, "106", encoder.CONTAINER)
            ready.side_effect = None
            child.stdout = ["busy\n"]
            with self.assertRaisesRegex(ValueError, "CUDA"):
                encoder.train(folder, job, progress.append, write)
            self.assertFalse(receipt.exists())
            child.stdout = ["epoch 1\n","reload\n","verified "+run+"\n"]
            encoder.train(folder, job, progress.append, write)
            self.assertEqual(json.loads(receipt.read_text())["run"], run)
            self.assertTrue(any("Epoch 1 of 2" in line for line in progress))
            source = command.call_args.kwargs["python_source"]
            self.assertIn("training_weight", source)
            self.assertTrue(command.call_args.kwargs["verify_store"])
            compile(source, "<worker>", "exec")
