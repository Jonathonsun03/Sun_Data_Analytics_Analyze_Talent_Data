# Prompts

This tree contains maintained instructions for model and Codex workflows. It
contains prompt assets, not executable scripts. R and Python entrypoints remain
under their respective `run/` trees; shell wrappers remain under `bin/`.

## Layout

- `lib/`: reusable prompt components loaded and assembled by code. The title
  classification base, definitions, and discovery assets live in
  `lib/title_classification/`; the publisher snapshots them into DuckDB.
- `run/`: complete task prompts selected by a person or a runner. Categories
  mirror the corresponding workflow or report family. Each prompt has one
  canonical source path, even when R, Python, and shell stages use it.
- `experimental/`: prompt trials that are not maintained workflow defaults.

Use the same category and matching names for one-to-one prompt and shell
entrypoint pairs so a maintainer can trace the prompt to its runner.

Use `run/` when the file can be handed to a model as the task specification.
Use `lib/` when code composes the file with other prompt parts before use.
Keep retired variants in a category-local `archive/`. Do not put generated
inputs, outputs, or logs in this tree; write them to the DataLake.

For a mixed workflow, document its prompt path, executable entrypoint, stage
ownership, and data handoffs in the workflow README. Update path references
when moving an existing prompt, and validate the affected runner before use.
