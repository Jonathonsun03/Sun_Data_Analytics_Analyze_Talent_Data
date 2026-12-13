"""Read CP13 reference labels and recover the exact archived model inputs."""

import json
from collections import defaultdict

from py_scripts.lib.lakehouse_connection import connect_lakehouse
from py_scripts.lib.qualitative_coding.text import squish
from py_scripts.lib.talent_lifecycle.policy import require_allowed
from py_scripts.lib.utils.paths import qualitative_batch_runs_root, unified_database_path

DATASET = "chat_monetary_growth_variance_30_video"
CODEBOOK = "chat_monetary_growth_v1"
CODE = "CP13"
RUNS = (
    "chat_monetary_growth_batch_002_20260523_233919",
    "chat_monetary_growth_batch_003_retry2_20260524_155507",
    "chat_monetary_growth_batch_004_retry_20260524_142243",
)
TALENTS = ("AVA1", "KAT2", "LEI3")


def require_study_allowed():
    for talent in TALENTS:
        require_allowed(talent)


def published_reference():
    with connect_lakehouse(unified_database_path()) as con:
        require_study_allowed()
        result = con.execute(
            """
            SELECT code_name, definition, codebook_version, codebook_checksum
            FROM qualitative.codebooks
            WHERE codebook_id = ? AND code_id = ?
            """,
            [CODEBOOK, CODE],
        ).fetchone()
        if not result or not result[1]:
            raise ValueError(f"Missing published definition for {CODEBOOK}/{CODE}")
        rubric = dict(zip(("name", "definition", "version", "checksum"), result))
        rows = con.execute(
            """
            SELECT t.transcript_line_id AS item_id, t.talent_code, t.video_id,
                   t.line_number, t.text AS snapshot_text, t.text_sha256,
                   t.legacy_row_id, c.request_custom_id, c.pipeline_run_id,
                   c.code_values[?]::INTEGER AS archived_label
            FROM qualitative.transcripts t
            JOIN qualitative.coding c USING (transcript_line_id)
            WHERE t.dataset_id = ? AND c.codebook_id = ?
              AND c.pipeline_run_id IN (SELECT unnest(?))
              AND t.source = 'chat' AND c.response_status = 'coded'
              AND c.needs_review IS FALSE AND c.code_values[?] IS NOT NULL
            ORDER BY t.talent_code, t.video_id, t.line_number, t.transcript_line_id
            """,
            [CODE, DATASET, CODEBOOK, list(RUNS), CODE],
        ).df()
    if rows["item_id"].duplicated().any() or set(rows["talent_code"]) != set(TALENTS):
        raise ValueError("Expected one archived CP13 decision per eligible row across all three talents")
    return rubric, rows


def read_batch_inputs(run, expected, definition):
    run_dir = qualitative_batch_runs_root() / run
    manifest = json.loads((run_dir / "manifest.json").read_text(encoding="utf-8"))
    if manifest["context_window_config"]["previous_rows"] != 4:
        raise ValueError(f"Unexpected context window in {run}")
    found = {}
    with (run_dir / "batch_input.jsonl").open(encoding="utf-8") as batch:
        for line in batch:
            request = json.loads(line)
            request_id = request["custom_id"]
            if request_id not in expected:
                continue
            payload = json.loads(request["body"]["input"][1]["content"])
            archived_definitions = [
                code["definition"] for code in payload["codebook"] if code["code_id"] == CODE
            ]
            if archived_definitions != [definition]:
                raise ValueError(f"Archived CP13 definition differs in {request_id}")
            for target in payload["target_rows"]:
                row_id = target["row_id"]
                if row_id not in expected[request_id]:
                    continue
                key = (request_id, row_id)
                if key in found:
                    raise ValueError(f"Duplicate archived target {key}")
                current = target["current_row"]
                prior = target["previous_context_rows"]
                if str(current["source"]).strip().lower() != "chat" or len(prior) > 4:
                    raise ValueError(f"Unexpected target or context at {key}")
                if target["row_number"] != current["row_number"] or any(
                    part["row_number"] != number
                    for number, part in enumerate(prior, target["row_number"] - len(prior))
                ):
                    raise ValueError(f"Unexpected context order at {key}")
                found[key] = (current, prior)
    if len(found) != sum(map(len, expected.values())):
        raise ValueError(f"Could not recover every eligible archived input for {run}")
    return found


def attach_archived_inputs(rows, definition):
    recovered = {}
    for run, group in rows.groupby("pipeline_run_id", sort=True):
        require_study_allowed()
        expected = defaultdict(set)
        for row in group.itertuples(index=False):
            expected[row.request_custom_id].add(row.legacy_row_id)
        recovered.update(read_batch_inputs(run, expected, definition))
    targets, contexts, quote_differences = [], [], 0
    for row in rows.itertuples(index=False):
        current, prior = recovered[(row.request_custom_id, row.legacy_row_id)]
        published_text = squish(row.snapshot_text)
        archived_text = current["text"]
        if row.line_number != current["row_number"]:
            raise ValueError(f"Archive and published line number diverge for {row.item_id}")
        if published_text != archived_text:
            # Some published snapshots retain CSV-escaped quotation marks.
            if published_text != archived_text.replace('"', '""'):
                raise ValueError(f"Archive and published text diverge for {row.item_id}")
            quote_differences += 1
        targets.append(current)
        contexts.append(prior)
    recovered_rows = rows.drop(columns=["snapshot_text", "legacy_row_id"]).assign(
        target=targets, context=contexts
    )
    return recovered_rows, quote_differences
