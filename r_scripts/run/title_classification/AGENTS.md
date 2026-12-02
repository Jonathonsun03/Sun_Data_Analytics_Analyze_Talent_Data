# Title workflow rules

- `catalog.videos` is the canonical current list of video titles. Query it for a full title inventory; do not use a CSV as classification input or maintain a second title registry.
- This directory owns maintained classification entrypoints. Reusable operations belong in `r_scripts/lib/title_classification/`; prompt components belong in `prompts/lib/title_classification/`.
- Select pending work from available catalog videos using the current title hash and active title version. Respect talent processing controls. Persist versioned results and run provenance in the existing DuckDB relations.
- Treat `Processed/Title_classification/` CSVs as derived exports. `Processed/Titles/` may hold a specifically requested raw-title export, but neither folder is authoritative state.
- Keep exploratory ENA, plots, and modeling out of classification runners. Document an analysis in `r_scripts/notebooks/` when promoting it to a maintained workflow.
- Before changing selection, publication, or export behavior, read this directory's README, `r_scripts/README.md`, and the root `AGENTS.md`; run the smallest relevant classification check.
