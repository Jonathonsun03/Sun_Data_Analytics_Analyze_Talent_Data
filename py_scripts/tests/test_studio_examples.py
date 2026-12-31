import unittest

from py_scripts.lib.model_training.studio_training import study_examples


class StudyExamplesTest(unittest.TestCase):
    def test_only_locked_first_decisions_in_their_assigned_group(self):
        state = dict(config=dict(split="mixed"), locked=False, answers=[
            dict(value="1", locked=True), dict(value="0", locked=True),
            dict(value="0", locked=True), dict(value="1"), dict(value="0", locked=True)])
        rows = [dict(id=i, video=v) for i, v in enumerate("abcd")]
        sample = dict(items=rows, order=[0, 1, 0, 2, 3], edges=[5],
                      roles=["train", "validation", "train", "train"])
        dataset = dict(members=dict(zip("abcd", sample["roles"])),
                       coverage={"a": dict(protected=False), "d": dict(protected=True)})
        self.assertEqual(study_examples(None, state, sample, dataset),
                         dict(train=[(rows[0], 1)], validation=[(rows[1], 0)]))
        dataset["members"]["a"] = "test"
        with self.assertRaises(ValueError):
            study_examples(None, state, sample, dataset)
