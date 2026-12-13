"""Build blind CP13 review samples and reconcile completed decisions."""

import pandas as pd

from py_scripts.lib.model_training.agreement import compare


def write_review_samples(directory, validation, train, cutoffs, seed):
    random_rows = validation.groupby("talent_code", group_keys=False).sample(
        frac=1, random_state=seed,
    ).groupby("talent_code").head(10)
    pool = validation.loc[~validation["item_id"].isin(random_rows["item_id"])]
    lei = pool.loc[pool["talent_code"].eq("LEI3")].copy()
    lei["near_cutoff"] = (lei["prior4_probability"] - cutoffs["prior4"]).abs()
    lei["confident_error"] = (lei["prior4_probability"] - lei["archived_label"]).abs()
    changes = lei.loc[lei["target-only_label"].ne(lei["prior4_label"])]
    errors = lei.loc[lei["prior4_label"].ne(lei["archived_label"])]
    targeted = pd.concat([
        changes.loc[changes["prior4_label"].eq(label)].nsmallest(10, "near_cutoff")
        for label in (0, 1)
    ] + [errors.nlargest(10, "confident_error"), lei.nsmallest(10, "near_cutoff")])
    targeted = targeted.drop_duplicates("item_id")
    validation_sample = pd.concat([
        random_rows.assign(sample="random"), targeted.assign(sample="LEI3_targeted"),
    ])
    training_errors = train.loc[train["prior4_label"].ne(train["archived_label"])].copy()
    training_errors["confidence"] = (
        training_errors["prior4_probability"] - training_errors["archived_label"]
    ).abs()
    train_sample = training_errors.sort_values(
        ["confidence", "item_id"], ascending=[False, True],
    ).groupby(["talent_code", "archived_label"]).head(8)
    for split, sample in (
        ("validation", validation_sample), ("train", train_sample.assign(sample="training_errors")),
    ):
        if sample.empty:
            raise ValueError(f"No candidates for the {split} review")
        blind = sample[["item_id", "target_text", "context_text"]].sample(frac=1, random_state=seed)
        blind.assign(human_cp13="", review_note="").to_csv(directory / f"{split}_blind.csv", index=False)
        sample[[
            "item_id", "talent_code", "sample", "archived_label", "target-only_label", "prior4_label",
        ]].to_csv(directory / f"{split}_reference.csv", index=False)


def read_review(directory, split):
    key = pd.read_csv(directory / f"{split}_reference.csv", dtype={"item_id": str})
    completed = pd.read_csv(
        directory / f"{split}_completed.csv", dtype={"item_id": str, "human_cp13": str},
    )
    if set(completed["item_id"]) != set(key["item_id"]):
        raise ValueError(f"Completed {split} review must contain exactly the blind sample IDs")
    if not completed["human_cp13"].isin(["0", "1"]).all():
        raise ValueError(f"Complete or adjudicate every {split} review label as 0 or 1")
    completed["human_cp13"] = completed["human_cp13"].astype(int)
    return key.merge(completed[["item_id", "human_cp13"]], on="item_id", validate="one_to_one")


def review_agreement(reviewed):
    return {
        sample: {
            source: compare(group["human_cp13"], group[source])
            for source in ("archived_label", "target-only_label", "prior4_label")
        }
        for sample, group in reviewed.groupby("sample")
    }
