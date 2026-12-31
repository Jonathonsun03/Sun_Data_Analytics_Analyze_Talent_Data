"""Seeded whole-stream review samples, without model labels or held-out targets."""

import hashlib
import json
import random
from collections import defaultdict, deque

from py_scripts.lib.model_training.studio_splits import REVIEW, catalog_roles
from py_scripts.lib.lakehouse_connection import connect_lakehouse
from py_scripts.lib.model_training.review_context import archived_rows, review_item
from py_scripts.lib.talent_lifecycle.policy import require_allowed
from py_scripts.lib.utils.paths import processed_root, unified_database_path
from py_scripts.lib.utils.sql_queries import load_sql_query


def frozen_path():
    return processed_root() / "model_training" / "cp13-v1"


def frozen_rubric():
    rubric = json.loads((frozen_path() / "study.json").read_text())["rubric"]
    return dict(rubric, code="CP13", book="Chat Monetary Growth")


def requested_count(config, available):
    size = config["size"]
    batches = config["batches"]
    if batches < 1 or (batches - 1) * size >= available:
        raise ValueError("Too many batches for this selection. Refresh the available count.")
    return min(available, size * batches)


def draw(groups, count, rng):
    for rows in groups.values():
        rng.shuffle(rows)
    if sum(map(len, groups.values())) < count:
        raise ValueError("Too few eligible chat messages. Reduce the sample or change the selection.")
    result = []
    while len(result) < count:
        keys = [key for key, rows in groups.items() if rows]
        rng.shuffle(keys)
        for key in keys:
            result.append(groups[key].pop())
            if len(result) == count:
                break
    return result


def frozen_rows(config):
    from py_scripts.lib.model_training.source import require_study_allowed


    require_study_allowed()
    subset = set(config["dataset"].get("ids", []))
    roles = REVIEW if config["split"] == "mixed" else (config["split"],)
    assignments = {}
    videos = set()
    with (frozen_path() / "private/examples.jsonl").open() as handle:
        for row in map(json.loads, handle):
            if assignments.setdefault(row["video_id"], row["split"]) != row["split"]:
                raise ValueError("Frozen stream appears in multiple groups.")
            if row["split"] not in roles:
                continue
            key = hashlib.sha256(row["video_id"].encode()).hexdigest()[:10]
            if subset and key not in subset:
                continue
            videos.add(key)
            yield row
    if subset and subset != videos:
        raise ValueError("This saved subset does not match the selected study group.")


def sample_frozen(config, rng, seen):
    from py_scripts.lib.model_training.nlp_remote import study_fingerprint

    config["dataset"]["study"] = frozen_path().name
    config["dataset"]["checksum"] = study_fingerprint(frozen_path())
    groups = defaultdict(list)
    for row in frozen_rows(config):
        if (row["video_id"], row["item_id"]) in seen:
            continue
        groups[row["talent_code"] if config["balanced"] else "all"].append(row)
    if not groups and seen:
        return []
    count = requested_count(config, sum(map(len, groups.values())))
    chosen = draw(groups, count, rng)
    history = archived_rows(sorted({r["pipeline_run_id"] for r in chosen}),
                            {r["video_id"] for r in chosen})
    return [dict(review_item(r, history), video=r["video_id"], role=r["split"], talent=r["talent_code"])
            for r in chosen]


def clock(seconds):
    hours, remainder = divmod(abs(int(seconds)), 3600)
    return ("-" if seconds < 0 else "") + f"{hours:02}:{remainder//60:02}:{remainder%60:02}"


def sample_catalog(con, ids, config, count, rng, seen=()):
    # Reservoir sampling keeps at most count contexts per stratum in memory.
    groups, totals = defaultdict(list), defaultdict(int)
    query = load_sql_query("unified_db", "qualitative", "studio_conversation.sql")
    result = con.execute(query, [ids])
    prior = deque(maxlen=20)
    last = None
    while block := result.fetchmany(4096):
        for video, talent, seconds, source, key, speaker, body in block:
            if video != last:
                prior.clear()
                last = video
            part = dict(source=source, timecode=clock(seconds), speaker=speaker, text=body)
            if source == "chat" and (video, key) not in seen:
                group = talent if config["balanced"] else "all"
                totals[group] += 1
                pool = groups[group]
                pos = len(pool) if len(pool) < count else rng.randrange(totals[group])
                if pos < count:
                    item = dict(part, id=key, video=video, talent=talent, context=list(prior))
                    if pos == len(pool):
                        pool.append(item)
                    else:
                        pool[pos] = item
            prior.append(part)
    return draw(groups, min(count, sum(totals.values())), rng)


def sample(config, *, count_only=False, seen=()):
    dataset = config["dataset"]
    rng = random.Random(config.get("seed"))
    if config["split"] not in (*REVIEW, "mixed"):
        raise ValueError("Only training and validation are available.")
    frozen = dataset["source"] == "cp13"
    if frozen:
        if count_only:
            return sum(1 for _ in frozen_rows(config))
        checksum = dataset.get("checksum")
        items = sample_frozen(config, rng, seen)
        if seen and checksum != dataset["checksum"]:
            raise ValueError("The frozen source changed. Keep this study separate.")
        if not items:
            return [], []
        ids = sorted({item["video"] for item in items})
    else:
        assignments = catalog_roles(dataset)
        roles = REVIEW if config["split"] == "mixed" else (config["split"],)
        ids = [v for v, role in assignments.items() if role in roles]
        if not ids:
            raise ValueError("Choose a nonempty group with unique streams.")
    with connect_lakehouse(unified_database_path()) as con:
        con.execute("SET threads = 4")
        channels = con.execute("""
            SELECT v.video_id, v.talent_code, v.channel_id, t.talent_name
            FROM catalog.videos v JOIN catalog.talents t USING (talent_code)
            WHERE v.content_type = 'live' AND v.video_id IN (SELECT unnest(?))
        """, [ids]).fetchall()
        if len(channels) != len(ids):
            raise ValueError("One or more streams are unavailable.")
        names = {}
        for video, code, channel, name in channels:
            require_allowed(code, channel)
            names[video] = (name or code).removesuffix("_Variance_Project").replace("_", " ")
        if not frozen:
            query = load_sql_query("unified_db", "qualitative", "studio_conversation.sql")
            available = con.execute(
                f"SELECT count(*) FROM ({query}) WHERE source = 'chat'", [ids]
            ).fetchone()[0]
            if count_only:
                return available
            count = config["size"] if seen else requested_count(config, available)
            items = sample_catalog(con, ids, config, count, rng, seen)
    for item in items:
        if not frozen:
            item["role"] = assignments[item["video"]]
        item["streamer"] = names[item["video"]]
    if len({(r["video"], r["id"]) for r in items}) != len(items):
        raise ValueError("Duplicate source messages detected.")
    return items, sorted({(code, channel) for _, code, channel, _ in channels})
