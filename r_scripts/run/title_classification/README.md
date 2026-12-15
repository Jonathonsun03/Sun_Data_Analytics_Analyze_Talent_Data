# Titles and title classification

## Source and flow

The unified DuckDB's `catalog.videos` is the current title inventory. Each row
has a `video_id`, current title, talent, availability, and related metadata.
Direct collection updates that catalog today. After PostgreSQL cutover,
the [nightly refresh](../../../bin/linux/analytics/README.md) copies the
committed video metadata and title hashes into the same relation. A newer
local observation stays in place until PostgreSQL catches up. Classification
continues to read the latest completed DuckDB snapshot, with its version,
prompt, active batch, results and normalization history intact.

The batch builder selects available videos without a result for the current
title hash and active `title_version_id`. It excludes paused talents. A new
video, changed title, or new active version becomes pending. Validated results
are stored in `classification.title_classification_results`; current status is
exposed by `classification.title_classification_status`. Source and execution
provenance use `ops.source_files` and `ops.pipeline_runs`.

## Where the code and files belong

| Purpose | Location |
| --- | --- |
| Maintained classification entrypoints | `r_scripts/run/title_classification/` |
| Reusable classification logic | `r_scripts/lib/title_classification/` |
| Versioned prompt source components | `prompts/lib/title_classification/` |
| Canonical current titles | `catalog.videos` in the unified DuckDB |
| Derived classified CSV exports | DataLake `Processed/Title_classification/` |
| Derived classification audit samples | DataLake `Processed/Title_classification/review/` |
| Optional raw-title CSV for a named consumer | DataLake `Processed/Titles/` |
| Exploratory title analysis | `r_scripts/run/Title_analysis/` (legacy; promote maintained analysis to `r_scripts/notebooks/`) |

`Title_analysis/Export_titles.r` is a separate, optional raw-title export from
talent analytics. It is not part of the classification pipeline. Use the catalog
for a complete current inventory; only run the export when a CSV is specifically
needed. `Title_analysis/Examine_titles.r` is exploratory analysis of classified
titles, not a classification stage.

`r_scripts/run/data_exploration/lifestyle_classification.r` filters a classified
export to rows labeled `lifestyle` for exploratory review. Its CSV is an audit
sample, not a rule source. Active rules come from the maintained prompt assets
and their published version snapshot.

See the root README for the maintained classification commands and lifecycle.

The batch and scheduler connections wait up to five minutes for the final
refresh marker or a conflicting DuckDB lock. Only connection attempts retry.
Current labels reach PostgreSQL clients at the next dashboard publication.

The scheduler probes pending state once under its existing scheduler lock.
An unreadable state aborts the run. Replacing pending state is transactional.
Batch preparation releases the reader before writing request files. CSV
exports release it before formatting. Remote submission and polling run in
separate processes without a database connection. Tag matching runs after
closing the reader and checks the source again under the writer lock before
publication. A changed input aborts publication and leaves the batch pending.
