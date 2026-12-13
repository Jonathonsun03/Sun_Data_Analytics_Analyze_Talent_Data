"""Join CP13 notebook reviews to local frozen text and prepare training examples."""

import json
import re

import pandas as pd

from py_scripts.lib.model_training.agreement_audit import ROW_KEY
from py_scripts.lib.model_training.nlp_remote import study_fingerprint
from py_scripts.lib.model_training.targeted_examples import (
    example_directory, freeze_examples, read_examples, validate_examples,
)
from py_scripts.lib.model_training.training import load_examples
from py_scripts.lib.model_training.troubleshooting_fit import training_streams

TEXT_COLUMNS = ["target_text", "context_text"]


def validation_review(study_dir, audit):
    if study_fingerprint(study_dir) != audit["study_sha256"]:
        raise ValueError("The worker and analytics frozen studies differ.")
    columns = ["talent_code", "error", "probability", *TEXT_COLUMNS]
    if not audit["sample"]:
        return pd.DataFrame(columns=columns)
    rows = load_examples(study_dir)
    validation_text = rows.loc[rows["split"].eq("validation"), [*ROW_KEY, *TEXT_COLUMNS]]
    sample = pd.DataFrame(audit["sample"]).merge(
        validation_text, on=ROW_KEY, how="left", validate="one_to_one", indicator=True,
    )
    if not sample["_merge"].eq("both").all():
        raise ValueError("Some sampled disagreements have no matching frozen validation text.")
    return sample[columns]


class TrainingReview:
    """Use the original 12 training streams for searches, previews, and freezing."""

    def __init__(self, study_dir):
        self.study_dir = study_dir
        self.study_sha = study_fingerprint(study_dir)
        study = json.loads((study_dir / "study.json").read_text(encoding="utf-8"))
        rows = load_examples(study_dir)
        self.train, self.videos = training_streams(rows.loc[rows["split"].eq("train")], 4, study["seed"])

    def search(self, terms):
        pattern = "|".join(re.escape(term.strip()) for term in terms if term.strip())
        if not pattern:
            raise ValueError("Enter at least one search term.")
        hits = self.train.loc[self.train["target_text"].str.contains(pattern, case=False, na=False)]
        groups = ["talent_code", "archived_label"]
        counts = hits.groupby(groups).size().rename("search_hits")
        preview = hits.sort_values("item_id").groupby(groups).head(5)
        return counts, preview[[*ROW_KEY, *TEXT_COLUMNS]]

    def preview(self, examples):
        draft = validate_examples(self.train, examples)
        preview = draft.merge(self.train[[*ROW_KEY, *TEXT_COLUMNS]], on=["item_id", "archived_label"])
        return preview[["talent_code", "archived_label", "boundary", *TEXT_COLUMNS, "item_id"]]

    def freeze(self, name, examples):
        if study_fingerprint(self.study_dir) != self.study_sha:
            raise ValueError("The frozen training data changed during review.")
        draft = validate_examples(self.train, examples)
        path = example_directory(self.study_dir, name) / "examples.json"
        if not path.is_file():
            return freeze_examples(self.study_dir, self.study_sha, name, self.train, examples)

        existing, _ = read_examples(self.study_dir, self.study_sha, name, self.train)
        if not existing.reset_index(drop=True).equals(draft.reset_index(drop=True)):
            raise ValueError("This name already holds a different set. Choose a new prefix in Setup.")
        return path
