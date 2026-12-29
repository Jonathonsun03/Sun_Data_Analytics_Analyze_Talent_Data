# AGENTS.md

## Repository role
- This repository is the main code-writing workspace.
- Keep project-specific prompts in `prompts/` within this repository.

## Notes and workflow documentation

- File research references and evidence in Obsidian under `02_Areas/Research & Work/Sources/Sun Data Analytics`. File personal working notes, pricing, session notes, and historical handoffs under `02_Areas/Research & Work/Notes/Sun Data Analytics`. For talent findings, record the source and scope, evidence counts, and definitions needed to reproduce the interpretation.
- In the Sun Data Analytics vault, reserve Archive for approaches attempted or implemented and later abandoned, replaced, or discontinued. Keep historical decisions, implementation logs, proposals, unfinished work, and earlier versions of continuing methods with their subjects. Keep mixed notes together and explain which part was discontinued. For archived approaches, attribute the outcome and record the documented reason and replacement when known. Leave uncertain cases in place and flag the uncertainty.
- Resolve the vault from `OBSIDIAN_VAULT_ROOT` in the local, ignored `.env`. Verify the vault and project folder before writing. If a session cannot write to that location, return the note in the session for filing. Do not recreate a repository notes folder or make a processing workflow depend on Obsidian.
- Document current architecture, operating instructions, validation steps, and handoffs between stages in the nearest workflow README. Put durable rules that agents must follow in the applicable `AGENTS.md`. Keep maintained model task instructions in `prompts/` and generated output and logs in the DataLake.
- Match maintained prompt categories and filenames to their shell entrypoints where the pairing is one-to-one. Keep per-stream summaries, cumulative channel summaries, and deeper thematic analyses in their existing output families. Use the maintained orchestrator and its talent scope when running only part of the workflow.

## Choose R, Python, and prompts
- First identify the deliverable and the maintained workflow that will produce it. Extend that workflow in its current language. For a new workflow, use the rules below; do not create parallel R and Python implementations without a concrete need.
- Choose R when the primary deliverable is a statistical analysis, model, visualization, Quarto report/dashboard, or data publication that builds on the maintained R lakehouse helpers. Examples: an ENA analysis, a report bundle, or publishing a qualitative coding dataset.
- Choose Python when the primary deliverable is a service integration, long-running worker, API/CLI automation, or Python-based model/data-processing pipeline. Examples: a Cloudflare synchronization, an inference service coordinator, or a Python qualitative-coding preparation step.
- Choose a prompt when the deliverable is the instructions given to a person or model: a task specification, coding rules, examples, or required output format. Store complete task prompts in `prompts/run/`, reusable prompt components assembled by code in `prompts/lib/`, and trials in `prompts/experimental/`. A prompt does not fetch data, schedule work, validate output, or publish results; a runner does those jobs.
- Choose an R or Python script when the task must execute repeatably: read inputs, invoke a model or API, validate data, transform it, or write outputs. Put its runnable entrypoint in that language's `run/` tree and reusable operations in `lib/`. A script may load a prompt as an input.
- A workflow may use all three: a prompt defines the model task, an R or Python runner loads and applies it, and either language may consume the resulting data through a documented interface. Do not duplicate the prompt text in both languages; keep one maintained source or an explicitly published immutable snapshot.
- When crossing languages, pass data through a documented file format, database relation, or command interface. State who owns the schema, version, validation, and publication step. Do not call into another language's private `lib/` files as an undocumented interface.
- Keep language-neutral SQL in `sql_queries/` when it is reused across languages. Keep language-specific query loading and parameter binding in the respective `lib/` tree.
- Document the R, Python, and prompt roles of a mixed workflow in its nearest workflow README, including its entrypoint and the path of each maintained prompt. If a new language is introduced, explain the capability it supplies and the interface between stages.

## Dashboard design
- Use the shared Sun Data Analytics theme in `r_scripts/notebooks/dashboards/branding.html` for every new or updated Quarto dashboard, including standalone editions. Match the main website and apps launcher with warm white backgrounds, navy typography, square white cards, thin neutral borders and blue top accents. Keep one visible frame per metric. Extend shared styles before adding local overrides.
- For editable date ranges, offer **1 week**, **30 days**, **90 days** and **All time** alongside custom dates. Use `dash_ui_snapshot_ranges()` and `dashboard_bind_snapshot_ranges()` for Shiny. Count inclusive calendar days back from the latest date in the authorized selection, clamp to available history and preserve existing Apply behavior.
- Check metric cards, readable filters, navigation and date controls at desktop and phone widths. See `r_scripts/lib/dashboard/README.md` for range validation.

## Data locations
- Read raw and intermediate data from `/mnt/datalake/`.
- Write non-code outputs, reports, and rendered artifacts to the configured DataLake.
- Resolve the configured talent DataLake root with the existing language-specific path helper; the local, untracked `.env` may set `TALENT_DATA_ROOT` (or `TALENT_DATALAKE_ROOT`) for this machine. Do not hard-code a host mount path in a script.
- Keep raw source files under the configured `Talent_data` root read-only. Write derived shared outputs under its sibling `Processed/` tree, organized by workflow. Store CT 106 qualitative model artifacts in its dedicated `Models/qualitative-codes/` trees as described below. Write run logs under the existing DataLake `Logs/` or `Processed/Logs/` convention used by that workflow. Do not write generated CSVs or logs to `prompts/` or the repository root.
- Use a specific output path override only when the caller explicitly supplies one. Preserve canonical database and publisher paths for workflows that already define them; do not create a parallel file as authoritative state.

## Qualitative coding models

- Run qualitative model training, prediction, and model evaluation on Proxmox NLP through the authenticated `pve-nlp` node and CT 106 (`llm-inference-new`). Confirm both host identities through SSH. If the node or required mounts are unavailable, stop the run and report the blocker. Data preparation and viewing saved results may run on the analytics machine.
- Keep CT 106 model documentation, settings, manifests, and evaluation results under `/opt/nlp-inference/Models/qualitative-codes/`. Keep weights, tokenizers, fitted vectorizers, and checkpoints in the mirrored tree under `/mnt/model-cache/nlp-inference/Models/qualitative-codes/`. Resolve these paths through configuration on CT 106. Keep frozen study data in the DataLake and reference it by identity and checksum.
- Use one folder per qualitative code, named from its published label in lowercase kebab case. For example, use `affectionate-appraisal-and-thanks/` for CP13. The parent README indexes the codes. The construct README records the code ID, codebook ID, version and checksum, definition, inclusion and exclusion criteria, and examples. Use the versioned lakehouse codebook as the source for the rubric.

```text
Models/qualitative-codes/
  README.md
  <qualitative-code-name>/
    README.md
    experiments/<run-id>/
    final/
```

- Store `manifest.json`, `metrics.json`, and row-level evaluation results in the experiment's documentation directory. Store fitted files under the matching cache directory's `model/` folder. Use a new run ID for each experiment and preserve completed runs. Record the base checkpoint revision or checksums, repository revision, dependency versions, seed, training settings, context format, cutoff, and exact train, validation, and test split. Record the execution node, container, and device.
- Place the selected model in the matching `final/` cache directory and its manifest and held-out metrics in the documentation directory's `final/`. Include native model files, tokenizer or vectorizer, runtime dependencies, input and preprocessing rules, label mapping, decision cutoff, and load command. Record the selected experiment run ID and verify the bundle reproduces its predictions. Register only the selected model in the existing live model manifest when deploying it.

## Canonical qualitative lakehouse
- The unified talent DuckDB is resolved with `talent_lakehouse_db_path()` from `r_scripts/lib/duckdb/db_connect.R`. Do not hard-code a container-specific DuckDB path.
- Reuse the shared `qualitative` schema before proposing any new qualitative tables:
  - `qualitative.transcripts` stores the selected semantic units, their exact coded-text snapshot, `video_id`, `talent_code`, and lineage back to existing chat or subtitle records.
  - `qualitative.codebooks` stores versioned code definitions and the metadata required to generate a codebook-specific wide view.
  - `qualitative.coding` stores coding-run results once, with code values in a generic map keyed by `code_id`.
- Raw transcript truth remains in `text.chat_messages` and `text.subtitle_units`. The text in `qualitative.transcripts` is an auditable snapshot of the exact semantic unit that was coded, not a replacement raw transcript store. Preserve `source_record_keys`, alignment status, and the text checksum when publishing.
- Retrieve titles, talent names, video metadata, analytics, and chat payment fields by joining the existing `catalog`, `analytics`, and `text` relations. Do not copy those dimensions into new qualitative tables.
- A new codebook is a new `codebook_id` in the shared tables plus a generated wide view. Do not create physical tables such as `qualitative.coding_cb_1` or `qualitative.coding_<project>`.
- Dataset membership is represented by `dataset_id` on `qualitative.transcripts`. Do not add a dataset registry or dataset-video bridge merely to restate the current rows; require a concrete metadata or many-to-many selection need first.
- Analysis code should call `load_qualitative_transcripts_wide()` and related helpers in `r_scripts/lib/import_data/qualitative_transcripts.R`. Do not add notebook-specific CSV import blocks for a dataset that has been published.
- Publish or update qualitative data through `r_scripts/run/publish_qualitative_coding.R`, which uses the transaction-safe helpers in `r_scripts/lib/duckdb/qualitative_publish.R`. Use `QUALITATIVE_PUBLISH_DRY_RUN=true` before a new source/codebook combination.
- Qualitative publishers must register source files in `ops.source_files` and coding executions in `ops.pipeline_runs`; do not create a second provenance or run-log system.
- Before adding a qualitative database helper, inspect `qualitative_schema.R`, `qualitative_publish.R`, and `qualitative_transcripts.R` and extend the existing abstraction when possible.

## Raw data protection
- Raw data in this repository and in mounted data directories is read-only unless explicitly told otherwise.
- Do not modify, overwrite, clean, reformat, or delete raw data files unless the user specifically requests it.
- You may read and inspect raw data to understand structure and support analysis.
- If a transformation is needed, write derived files to an output, staging, or processed-data location instead of changing the raw source.

## File creation rules
- Do not create new scripts in the DataLake.
- Do not create files in the repository root.
- Do not create new ad hoc script directories such as additional `r_scripts/`, `scripts/`, `Scripts/`, or task-specific script folders.
- Repository R scripts live under `r_scripts/`.
- New Python scripts belong under `py_scripts/`.
- Put reusable Python helper functions and shared modules in `py_scripts/lib/`.
- Put runnable Python entrypoint scripts in `py_scripts/run/`.
- Put reusable, language-neutral SQL query files in `sql_queries/`.
- Keep Python and R query loaders in their respective `lib/` directories; do not store SQL queries under `prompts/`.
- Do not create new Python scripts in legacy locations such as `r_scripts/`, `Scripts/tasks/`, `Scripts/lib/`, or other non-`py_scripts/` folders.
- Before creating a new Python script, check whether an existing script or helper can be extended or reused.
- Keep prompt experiments in `prompts/experimental/` unless told otherwise.

## Safety
- Before making changes, explain the plan briefly.
- Prefer small, high-confidence edits.
- Do not move or rename major files unless explicitly asked.

## Modular code structure
- Keep executable scripts thin: load configuration, call named library operations, and report results. Put implementation in the relevant language's `lib/` subsystem.
- Give each module one coherent responsibility. Separate configuration, API/transport calls, machine lifecycle, persistence, transformation, and orchestration when they change or are tested independently.
- Do not accumulate a subsystem in a generic `utils` file. Create or extend a named library under the existing `lib/` tree, with a README mapping responsibilities and its public entrypoint.
- Aim for modules under 200 lines and functions under 60 lines. Before crossing either threshold, extract cohesive operations; if splitting would obscure a single algorithm, document the concrete exception in the subsystem README. These are design review thresholds, not a reason to compress code or create arbitrary fragments.
- When extending an already long script, extract the responsibility being changed instead of adding another large inline block. Keep unrelated refactoring out of scope.
- Keep module dependencies explicit and acyclic. Loaders should only load definitions, never start jobs, call services, or mutate runtime state outside their local in-memory setup.
- Preserve public interfaces during refactoring where practical; compatibility files must remain thin forwarding loaders without duplicate implementation.
- Validate module boundaries with the smallest relevant behavioral checks, including error/cleanup paths when moving lifecycle code.

## Required context before editing
- Before changing files, read the repository-level `AGENTS.md` and any more specific `AGENTS.md` files in the target path.
- Before editing a file, look for relevant READMEs from the repository root down to the file's directory. Read the nearest README first, then any parent READMEs that explain the subsystem.
- For work under `r_scripts/`, read `r_scripts/README.md` before making changes. Also read any README in the target subdirectory or its nearest documented parent, such as `r_scripts/lib/ENA_prep/README.md`.
- For work under `py_scripts/`, read `py_scripts/README.md` before making changes. Also read the nearest README under the target path when one exists.
- For work under `sql_queries/`, read `sql_queries/README.md` before adding or editing SQL queries.
- For work under `prompts/`, read `prompts/README.md` and the nearest prompt-family README before editing prompt text.
- If no README exists for the target area, inspect neighboring files to infer the local pattern before editing.
- In the work summary, mention which README or local context files were consulted when the task changes code, prompts, or analysis workflow.

## R style guide
- Use the tidyverse style guide and Google R style guide as the default style references, with local consistency taking precedence when a file already has a clear pattern.
- Prefer readable one-line function calls when they fit comfortably, especially for simple calls such as `source(here::here("r_scripts", "lib", "utils", "source_dir.r"))`.
- Break function calls across lines when a one-line call would be hard to scan, when arguments have meaningful names, or when the line would become long.
- When breaking calls across lines, put one argument per line, align by indentation rather than manual spacing, and keep the closing parenthesis on its own line.
- Use two-space indentation for R code.
- Put spaces around infix operators such as `<-`, `=`, `%>%`, `==`, `+`, and `-`.
- Prefer `<-` for assignment.
- Use explicit namespaces for non-core helper calls in shared utilities when that makes dependencies clearer, for example `purrr::walk()` in a utility that may be sourced before `library(purrr)`.
- Keep library imports and source statements near the top of runnable scripts, ordered from general setup to project helpers.
- Prefer small, named helper functions over long ad hoc blocks in notebooks or runnable scripts when logic is reused.
- Avoid broad restyling in unrelated files. When touching messy code, improve the formatting only around the lines needed for the current task unless the user asks for a larger cleanup.

## R formatting and checks
- Before committing substantial R edits, parse the touched R files with `Rscript` or run the smallest relevant script-level check.
- Use `styler` only when it is already available in the project environment or the user asks to install/configure it.
- Do not run a whole-project formatter unless the user explicitly requests it; prefer scoped formatting of touched files or touched regions.
- When adding shared R helpers, place them in the relevant `r_scripts/lib/` subdirectory and source them from runnable scripts instead of duplicating helper definitions.

## Generated analysis file policy
- Treat previously generated analysis outputs as read-only unless the current task explicitly targets them.
- Do not use generated outputs as primary evidence for new analysis unless the user explicitly requests a comparison or audit.
- When a task defines completion by output files, check for those files first and skip completed units of work unless asked to rerun them.

## Talent lifecycle controls
- Archive disables retrieval only; pause disables downstream processing only. Neither deletes data.
- Read `py_scripts/lib/talent_lifecycle/README.md` before changing lifecycle behavior.
- New maintained workers must check the shared policy before work and at safe checkpoints.
- Do not reuse catalog visibility or client permissions as processing state.
