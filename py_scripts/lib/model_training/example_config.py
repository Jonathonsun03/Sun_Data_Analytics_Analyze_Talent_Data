"""Read analyst-authored CP13 contrast sets from TOML."""

import tomllib


def load_example_config(path):
    """Read named CP13 boundaries with positive and negative item ID lists."""
    with path.open("rb") as source:
        boundaries = tomllib.load(source)
    examples = []
    for boundary, groups in boundaries.items():
        if not isinstance(groups, dict) or groups.keys() != {"positive", "negative"}:
            raise ValueError(f"{boundary!r} needs positive and negative item ID lists in {path.name}")
        for group, label in (("positive", 1), ("negative", 0)):
            item_ids = groups[group]
            if not isinstance(item_ids, list) or not item_ids or not all(
                isinstance(item_id, str) and item_id.strip() for item_id in item_ids
            ):
                raise ValueError(f"{boundary!r} needs a nonempty {group} item ID list in {path.name}")
            examples.extend(
                {"item_id": item_id, "archived_label": label, "boundary": boundary}
                for item_id in item_ids
            )
    return examples
