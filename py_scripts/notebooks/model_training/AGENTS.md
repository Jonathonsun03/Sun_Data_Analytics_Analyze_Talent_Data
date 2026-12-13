# Qualitative model training notebooks

These instructions apply to the construct notebooks in this directory. Follow the [repository AGENTS.md](../../../AGENTS.md) for model execution, storage, and data handling. Use [CP13](cp_13/01_baseline_and_context.qmd) as the worked example and the [model training README](../../lib/model_training/README.md) for the maintained Python workflow.

## What each notebook teaches

- Use one self-contained QMD per construct. Open with the research question and current status. Include the published code ID, definition, codebook version, eligible row types, and examples that explain close coding boundaries.
- Write one chronological decision record. For each decision, state the question, the options that were tested, what the script did, what the results showed, and why those results support the next step. Include error tradeoffs when they matter. Keep routine attempts in run records. Mark pending comparisons and selections explicitly.
- Show the actual commands and the Python code behind each material decision. Include the input preparation, split, model fitting, and scoring logic used to obtain the reported results. Link from each decision to longer code blocks within the same QMD. Identify the source revision for completed runs where available and label any reconstructed teaching example as such.
- Render the commands and code as visible, copyable blocks. Rendering should work offline with the recorded results. Run commands deliberately through the maintained entrypoints in `py_scripts/run/model_training/`, with implementation in `py_scripts/lib/model_training/`. Keep private study files and row-level results in their governed locations and use approved excerpts or saved aggregate counts for teaching examples.

## Study design and agreement

- Use [pre-modeling checks](pre_modeling.qmd) when preparing a construct's frozen study. Reference the study ID, checksum, and readiness findings in the construct notebook.
- Work with whole streams and one code at a time. Assign each `video_id` to exactly one of training, validation, or test. The model makes one decision per eligible target row. For CP13, targets are chat messages, and prior chat or subtitle rows may supply context.
- Use the original archived decisions as the reference for label reproduction. Freeze the eligibility rules, exact target text, saved context, source row IDs, codebook version and checksum, seed, and stream assignments. Record exclusions and duplicate handling. Keep the human intercoder agreement study for its own phase.
- Use the same frozen study and eligible test rows for matched runs. Change the factor named in the question and keep the other settings fixed. For the CP13 context comparison, use target-only and target plus up to four preceding rows from the same stream. Preserve chronological order and reset context at stream boundaries.
- Fit on training streams and use validation streams for tuning and checkpoint and cutoff selection. Lock those choices before scoring the held-out streams. Lead with Cohen’s κ against the archived labels and report the sample size, positive support, precision, recall, F1, and confusion counts so readers can see what drove the result.

## Running and recording experiments

- Use the authenticated `pve-nlp` host and CT106 (`llm-inference-new`) for new fitting, prediction, and model evaluation. Verify the host and container identities, dedicated model mount and mapping, and frozen study fingerprint before model work. Verify CUDA for ModernBERT. Stop if a required check fails. Analytics can prepare frozen inputs and review saved results, including the historical CPU baseline.
- Consult the [Proxmox NLP capability audit](../../lib/model_training/README.md#proxmox-nlp-capability-audit) and reuse the recorded tests for the audited configuration. Repeat the affected capability test when the configuration changes. Keep the launcher's live checks in place.
- Document the preflight and the **small training test**, including the command, success criteria, and recorded result. The small training test checks that training, bounded validation, saving, and reloading work and records memory use. Its validation result is diagnostic. Use the full matched comparison to answer the research question.
- Give each experiment a unique run ID and preserve completed runs. Use the manifest to record the study and split checksums, codebook version, worker revision, base checkpoint revision, training settings, context, cutoff, software versions, and execution device. Cite the run ID and saved metrics when recording a result in the QMD.
- Keep metadata in the CT106 service checkout’s `Models/qualitative-codes/` tree. Keep base weights, checkpoints, tokenizers, and fitted artifacts physically in the matching tree on the dedicated CT106 model cache. Follow the repository layout for `experiments/<run-id>/` and `final/`. Promote a model after documenting the selection, recording its held-out metrics, and verifying the saved bundle reproduces its predictions after reload.
