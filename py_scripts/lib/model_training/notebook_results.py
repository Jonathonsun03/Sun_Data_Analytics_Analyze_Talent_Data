"""Compare a CP13 control with one or more weighted fits."""

import pandas as pd

FIELDS = ["n", "reference_positive", "kappa", "f1", "precision", "recall", "fp", "fn"]
CHANGE_FIELDS = ["kappa", "f1", "fp", "fn"]


def comparison_tables(results):
    """Return overall metrics and changes from the control, also broken down by talent."""
    overall = pd.DataFrame({role: report["overall"] for role, report in results.items()}).T
    weighted = overall.drop(index="control").loc[:, CHANGE_FIELDS]
    change = weighted - overall.loc["control", CHANGE_FIELDS]
    by_talent = pd.concat({
        role: pd.DataFrame(report["by_talent"]).T for role, report in results.items()
    }, names=["fit", "talent"])
    control_by_talent = by_talent.loc["control", CHANGE_FIELDS]
    weighted_by_talent = by_talent.drop(index="control", level="fit")[CHANGE_FIELDS]
    talent_changes = weighted_by_talent.sub(control_by_talent, level="talent")
    return overall[FIELDS], change, by_talent[FIELDS], talent_changes


def validation_reports(refits, example_sets):
    """Check the recorded fit settings before comparing validation metrics."""
    control = refits["control"]
    fit_fields = ("backend", "epochs", "batch_size", "context")
    selection_fields = ("baseline_run", "baseline_manifest_sha256", "training_videos", "training_rows")
    control_selection = control["selection"]
    if control_selection["example_set"] is not None:
        raise ValueError("The control must be the unweighted fit.")
    for name, run in refits.items():
        if name == "control":
            continue
        selection = run["selection"]
        if selection["example_set"] != example_sets[name]:
            raise ValueError(f"{name} used a different frozen example set.")
        if any(run[key] != control[key] for key in fit_fields) or any(
            selection[key] != control_selection[key] for key in selection_fields
        ):
            raise ValueError(f"{name} and the control do not share the same training settings.")
    return {name: run["validation"] for name, run in refits.items()}
