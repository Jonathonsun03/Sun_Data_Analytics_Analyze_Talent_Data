"""Route first decisions using the immutable stream assignment at sampling time."""

SPLITS = ("train", "validation", "test")
REVIEW = SPLITS[:2]


def catalog_roles(dataset):
    ids = dataset["ids"]
    groups = dataset["groups"]
    if len(ids) != len(set(ids)) or any(type(g) is not int or g not in range(3) for g in groups):
        raise ValueError("Each stream needs exactly one valid assignment.")
    return {video: SPLITS[g] for video, g in zip(ids, groups, strict=True)}


def queue_manifest(config, items, order, edges):
    manifest = dict(order=order, edges=edges)
    if config.get("split") == "mixed":
        roles = [item["role"] for item in items]
        if any(role not in REVIEW for role in roles):
            raise ValueError("Reserved streams cannot enter blind review.")
        manifest["roles"] = roles
    return manifest


def positions(state, manifest, primary, role):
    if state.get("parent"):
        return []
    split = state["config"].get("split")
    if split != "mixed":
        return primary if split == role else []
    roles = manifest["roles"]
    return [i for i in primary if roles[manifest["order"][i]] == role]


def counts(state, manifest, primary):
    result = {}
    for role in REVIEW:
        indices = positions(state, manifest, primary, role)
        yes = sum(state["answers"][i]["value"] == "1" for i in indices)
        result[role] = dict(n=len(indices), yes=yes)
    return result
