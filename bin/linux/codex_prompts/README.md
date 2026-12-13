`bin/linux/codex_prompts/` contains the maintained shell entry points for the Codex prompt workflows in this repository.

The maintained prompt specs intentionally mirror this folder tree under `prompts/`.
Each prompt category should document its local naming and archive rules with a nearby `README.md`.

## Canonical entry points

Use the scripts inside the category folders as the real run targets:

- `streamer_personality_pipeline/run_streamer_personality_pipeline.sh`
- `streamer_personality/streamer_personality_open_coding.sh`
- `shared_qualities/shared_behavior_baseline.sh`
- `streamer_personality/streamer_personality_qualitative_codebook.sh`
- `streamer_personality/streamer_personality_unique_features.sh`
- `streamer_personality/streamer_personality_profile.sh`
- `chat_personality_pipeline/run_chat_personality_pipeline.sh`
- `chat_personality/chat_personality_open_coding.sh`
- `chat_personality/chat_shared_behavior_baseline.sh`
- `chat_personality/chat_personality_unique_features.sh`
- `chat_personality/chat_personality_qualitative_codebook.sh`
- `chat_personality/chat_personality_profile.sh`
- `overall_themes/overall_channel_summary.sh`
- `summaries/stream_summary_codex.sh`
- `summaries/stream_summary_codex_scheduled.sh`
- `monetary/monetary_summary_classification.sh`
- `monetary/money_timestamps_incremental.sh`
- `all_analysis/run_stream_analysis_pipeline.sh`

## Full stream analysis pipeline

Use this when you want to run the maintained qualitative analysis stack in dependency order:

- `all_analysis/run_stream_analysis_pipeline.sh --talent "<exact talent folder name>"`

That runner calls:

1. `summaries/stream_summary_codex.sh`
2. `overall_themes/overall_channel_summary.sh`
3. `monetary/money_timestamps_incremental.sh`
4. `monetary/monetary_summary_classification.sh`
5. `streamer_personality_pipeline/run_streamer_personality_pipeline.sh`

Useful options:

- `--summary-limit N` caps missing/empty per-stream summaries for catch-up runs.
- `--skip-summaries`, `--skip-overall`, `--skip-monetary`, and `--skip-personality` let you rerun only part of the stack.
- `--dry-run` prints the commands without launching Codex runs.

The old `summary_classification` naming is now represented by `overall_channel_summary` outputs. Downstream scripts still know how to fall back to legacy summary-classification paths where they exist.

### Summary and thematic outputs

Under each talent's `stream_summaries/`, use `stream_summary_codex/` for
individual streams, `overall_channel_summary/current/` and its sibling
`snapshots/` for cumulative channel summaries, and `overall_themes/` for
monetary and personality analysis. Use the full runner's talent and stage
flags above when rebuilding only part of the workflow.

## Streamer personality pipeline

The personality workflow is designed as a staged qualitative pipeline rather than a single summary pass.

Start with the full runner when you want the complete workflow:

- `streamer_personality_pipeline/run_streamer_personality_pipeline.sh --talent "<exact talent folder name>"`

The dedicated runner docs are in:

- `streamer_personality_pipeline/README.md`

### 1. Talent-local open coding

Run:
- `streamer_personality/streamer_personality_open_coding.sh`

What it does:
- builds each talent's retained open codes
- collects evidence rows from stream-derived text
- creates the talent-local qualitative base

Why it exists:
- uniqueness should not be inferred directly from vague impressions
- this step identifies recurring, text-supported behavior patterns for each talent first

Typical outputs:
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Talent_data/<talent>/stream_summaries/overall_themes/personality_open_coding/...`

### 2. Cross-talent shared baseline

Run:
- `shared_qualities/shared_behavior_baseline.sh`

What it does:
- compares the talent-local open-coding outputs across the set
- identifies shared interaction patterns
- builds the cross-talent baseline used to separate common behavior from distinctive behavior

Why it exists:
- many streamer traits are common across the dataset
- without a shared baseline, downstream profiles tend to overstate generic traits as unique

Typical outputs:
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Processed/Talent_Data/Qualitative Codebooks/concept_areas/interaction_views/monetary_personality_shared/current/...`

### 3. Talent-unique features

Run:
- `streamer_personality/streamer_personality_unique_features.sh`

What it does:
- compares each talent's open-coded patterns against the shared baseline
- identifies what falls outside the baseline
- identifies distinctive versions of shared behaviors

Why it exists:
- this is the step that answers what makes a streamer non-interchangeable
- it is downstream of both open coding and shared-baseline modeling on purpose

Typical outputs:
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Talent_data/<talent>/stream_summaries/overall_themes/personality_unique_features/...`

### 4. Cross-talent qualitative code log

Run:
- `streamer_personality/streamer_personality_qualitative_codebook.sh`

What it does:
- maintains a cumulative cross-talent qualitative code log
- updates primary and secondary qualitative codes over time
- supports adding, revising, merging, and splitting codes as the corpus grows

Why it exists:
- this is the reusable coding registry that sits above individual talent outputs
- it preserves continuity while still allowing recoding when better structure emerges

Typical outputs:
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Processed/Talent_Data/Qualitative Codebooks/concept_areas/definitions/monetary_personality/...`

### 5. Broader personality profile

Run:
- `streamer_personality/streamer_personality_profile.sh`

What it does:
- produces the broader monthly and overall personality synthesis
- can describe stable traits and shifts over time

Why it exists:
- this is the readable synthesis artifact, not the raw coding layer
- it complements the uniqueness report rather than replacing it

Typical outputs:
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Talent_data/<talent>/stream_summaries/overall_themes/personality_profile/...`

## Chat personality profile

Start with the full runner when you want the complete workflow:

Run:
- `chat_personality_pipeline/run_chat_personality_pipeline.sh`

That runner calls:

1. `chat_personality/chat_personality_open_coding.sh`
2. `chat_personality/chat_shared_behavior_baseline.sh`
3. `chat_personality/chat_personality_unique_features.sh`
4. `chat_personality/chat_personality_qualitative_codebook.sh`
5. `chat_personality/chat_personality_profile.sh`

Run:
- `chat_personality/chat_personality_profile.sh`

What it does:
- analyzes the chat community's visible interaction style around each talent
- keeps chat personality separate from streamer personality
- uses streamer/subtitle rows only as local context for what chat is responding to

Typical outputs:
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Talent_data/<talent>/qualitative coding/chat data/chat_personality_profile.md`
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Talent_data/<talent>/qualitative coding/chat data/chat_personality_evidence_log.csv`
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Talent_data/<talent>/qualitative coding/chat data/chat_personality_state.json`

## Why this design works

This pipeline is intentionally split into layers:

- `personality_open_coding` finds talent-local recurring patterns from text-derived evidence
- `shared_behavior_baseline` defines what is common across the dataset
- `personality_unique_features` identifies what is distinctive only after that baseline exists
- `personality_profile` turns the analysis into a broader human-readable synthesis

That separation matters because it reduces two common failure modes:

- generic streamer traits being mislabeled as unique
- downstream profiles converging into interchangeable summaries

In short:
- local coding builds evidence
- shared baseline builds comparison
- unique features build contrast
- profile builds readable synthesis

## Other workflow groups

### Summaries

- `summaries/stream_summary_codex.sh`
  - creates per-stream summary markdown files from `text_playback/*.csv`
  - writes to `<talent>/stream_summaries/stream_summary_codex/`
- `summaries/stream_summary_codex_scheduled.sh`
  - scans talent folders for missing or empty per-stream summaries
  - runs `stream_summary_codex.sh` with a capped `--limit`
  - uses a lock so scheduled runs do not overlap
  - defaults to the 12:04 AM-5:05 AM window and a cap of 20 summaries

### Overall Themes

- `overall_themes/overall_channel_summary.sh`
  - runs the maintained overall-channel prompt through Codex
  - consumes existing per-stream summaries and builds cumulative overall channel summary artifacts
  - writes to `<talent>/stream_summaries/overall_channel_summary/`

### Monetary

- `monetary/monetary_summary_classification.sh`
- `monetary/money_timestamps_incremental.sh`
- used for money-related classification and timestamp extraction

## Logging

All wrappers write logs to the datalake under:
- `/mnt/datalake/DataLake/Sun_Data_Analytics/Processed/Logs/codex_prompts/`

The log directory mirrors this `bin/linux/codex_prompts/` tree, with one folder per shell entry point:
- `streamer_personality/streamer_personality_open_coding/`
- `streamer_personality/streamer_personality_profile/`
- `streamer_personality/streamer_personality_unique_features/`
- `chat_personality/chat_personality_profile/`
- `chat_personality/chat_personality_open_coding/`
- `chat_personality/chat_shared_behavior_baseline/`
- `chat_personality/chat_personality_unique_features/`
- `chat_personality/chat_personality_qualitative_codebook/`
- `overall_themes/overall_channel_summary/`
- `shared_qualities/shared_behavior_baseline/`
- `summaries/stream_summary_codex/`
- `summaries/stream_summary_codex_scheduled/`
- `monetary/monetary_summary_classification/`
- `monetary/money_timestamps_incremental/`

Codex-driven wrappers also write a final-message markdown file alongside the `.log` file in that same per-script folder.

## Maintenance rule

Keep only the categorized scripts in this directory tree as the maintained entry points.
Use dedicated workflow folders, such as `streamer_personality_pipeline/`, for multi-step runners that coordinate scripts from more than one category.

## Processing controls

Prompt wrappers check the shared lifecycle policy before launching Codex. If any
talent is paused, an unscoped launch is blocked; select an enabled talent with
`--talent` instead. Already-running Codex jobs may complete. See the lifecycle
subsystem README for the cooperative boundaries and deployment requirements.
