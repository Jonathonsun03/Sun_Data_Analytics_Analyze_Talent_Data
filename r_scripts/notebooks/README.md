# R Notebooks

This directory is the canonical home for interactive R analyses and rendered
notebook sources.

## Layout

- `dashboards/`
  - interactive and published dashboard notebooks
  - `dashboards/portfolio_dashboard/dashboard.qmd` compares assigned talents,
    portfolio gains, content performance and animated metric paths
  - `dashboards/community_dashboard/dashboard.qmd` is the permission-scoped
    Shiny dashboard for chatter community shape, participation, and overlap
  - `dashboards/company_dashboard/dashboard.qmd` is the company-level Shiny
    dashboard for selecting a company, its talents, and an analytics date range
  - `dashboards/individual_videos/dashboard.qmd` is the permission-scoped Shiny
    dashboard for inspecting one video's metric history across daily snapshots
  - `dashboards/data_admin/raw_data_dashboard/dashboard.qmd` is the read-only
    administration dashboard for raw talent data, cleaned-transcript processes,
    and title-classification diagnostics
- `models/`
  - model development, evaluation, diagnostics, and model explainers
  - group related notebooks by analytical family, such as `day_of_week/` or
    `ena/`
- `reports/`
  - descriptive and project-facing reports that primarily present results
- `tests/`
  - executable notebooks that validate repository or environment behavior
  - `title_classification_pipeline.qmd` documents the mixed R/Python title
    pipeline and runs read-only health checks against the unified DuckDB
  - `tests/transcript_cleaning/pipeline_overview.qmd` documents the complete
    subtitle-cleaning, FullStop sentence-reconstruction, DuckDB publication,
    and backfill design
  - `tests/transcript_cleaning/stream_example.qmd` and `short_example.qmd`
    execute focused, real-data quality demonstrations for the two content types

## Boundaries

- Put reusable functions in `r_scripts/lib/`; notebooks should source those
  helpers instead of duplicating stable model logic.
- Put unattended or scheduled workflow entrypoints in `r_scripts/run/`.
- Do not create another `notebooks/` directory under `r_scripts/run/`.
- Resolve repository paths with `here::here()` and DataLake paths with the
  shared DataLake path helpers.
- Write non-code outputs and newly rendered artifacts to `/mnt/datalake/`
  unless an existing tracked artifact is explicitly being maintained.

## Model notebook families

- `models/day_of_week/`
  - weekday and topic-by-weekday modeling notebooks and their explainer
- `models/ena/variance/`
  - the Variance qualitative ENA and donation prediction notebook
- `models/ena/test/`
  - earlier ENA test analyses retained for reference
- `models/ena/money_chat/`
  - interactive monetary-chat ENA analysis
