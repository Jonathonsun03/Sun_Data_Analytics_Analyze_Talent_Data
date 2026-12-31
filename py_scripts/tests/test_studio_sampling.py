"""Synthetic sampling checks. No training or model evaluation."""

import unittest

import pandas as pd

from py_scripts.lib.model_training.studio_sampling import select_labels
from py_scripts.lib.model_training.studio_encoder_worker import encoder_rows
from py_scripts.lib.model_training.studio_training import summarize


class SamplingTests(unittest.TestCase):
    def setUp(self):
        self.groups = dict(A="train", B="train", C="validation", D="test", E="validation")
        self.rows = [dict(video_id=v, item_id=v+str(i), split=role, archived_label=i%2)
                     for v, role in self.groups.items() for i in range(16)]
        self.plan = dict(train=["A"], validation=["C"], test=["D"], yes=2, no=5)
        self.settings = dict(source="automated", speaker="Disabled", seed=7, sample=self.plan)

    def test_repeatability_counts_and_prediction_scope(self):
        labels = select_labels(self.rows, self.settings, self.groups, set(), {})
        self.assertEqual(labels, select_labels(reversed(self.rows), self.settings, self.groups, set(), {}))
        self.assertEqual((len(labels), sum(labels.values())), (7, 2))
        self.assertTrue(all(k.startswith("A") for k in labels))
        request = dict(settings=self.settings, labels=labels)
        train, valid = encoder_rows(pd.DataFrame(self.rows), request)
        self.assertEqual(set(train.item_id), set(labels))
        self.assertEqual(set(valid.video_id), {"C", "E"})
        with self.assertRaises(ValueError):
            encoder_rows(pd.DataFrame(self.rows), dict(request, labels={"D1":1}))

    def test_only_eligible_human_decisions(self):
        settings = dict(self.settings, source="human")
        human = {"A"+str(i):int(i<2) for i in range(7)}
        labels = select_labels(self.rows, settings, self.groups, set(), dict(human, D2=1))
        self.assertEqual(labels, human)
        train, _ = encoder_rows(pd.DataFrame(self.rows), dict(settings=settings, labels=labels))
        self.assertEqual(dict(zip(train.item_id, train.archived_label)), human)

    def test_reject_invalid_roles_counts_and_overlap(self):
        for change in (dict(train=["D"]), dict(test=["C"]), dict(validation=[]),
                       dict(train=["A","A"]), dict(yes=9), dict(no=0), dict(no=1.5)):
            with self.assertRaises(ValueError):
                select_labels(self.rows, dict(self.settings, sample=dict(self.plan, **change)),
                              self.groups, set(), {})
        with self.assertRaises(ValueError):
            select_labels(self.rows, self.settings, self.groups, {"A"}, {})

    def test_no_test_or_validation_labels_returned(self):
        result = summarize(self.groups, "cp13", {}, {"A"}, {"A":{1:12}}, None)
        self.assertEqual(result["coverage"]["A"]["automated"]["yes"], 0)
        for video in ("C","D"):
            self.assertEqual(set(result["coverage"][video]), {"messages"})
