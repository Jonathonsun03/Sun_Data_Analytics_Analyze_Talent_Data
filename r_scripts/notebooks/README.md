# R Notebooks

This directory is the canonical home for interactive R analyses and rendered
notebook sources.

## Layout

- [R data access manual](demos/r_data_access_manual.qmd)
  - Start here for a no-SQL video history, query examples and a searchable
    function index. Live-data recipes are manual only. Render both demos in
    the same configured Processed/Talent_Data/Dashboard_demo folder so the
    standalone HTML guides link to each other. The same-day example checks
    the joined row count against daily coverage before summarizing views.
    The calendar join exposes dates with no observations.
- `demos/explore_lakehouse.qmd`
  - Run the chunks in order to discover tables and columns, select a talent,
    and plot a video history. The default uses synthetic JohnnySuncakes data.
    Set `use_live` only in a private session. A pilot child uses the approved
    reader queries and skips unrestricted metadata browsing. Keep rendered
    results in the configured DataLake. Compare the seven-day summary across
    embedded and restricted runs using the same fixture. The local SQL
    example registers only the selected week in memory. It checks the
    result against R and sends no custom SQL to the owner. For the current
    demo expect seven observations at or above the mean, all tied at 24,163.

- `dashboards/`
  - interactive and published dashboard notebooks
  - The five analytics dashboards include `dashboards/navigation.html`.
    Deploy the portal Worker first, then re-render the dashboards with
    this include and their matching R library. See the
    [access audit and rollout](../lib/dashboard/README.md#contextual-navigation-and-access-audit).
    Keep administration and static reports separate from customer navigation.
  - `dashboards/branding.html` places the dashboard title and logo together at
    the top right of the six Shiny dashboards and the standalone Talent report.
    The image embeds the website's `assets/logos/sda-logo-full.svg` so clients
    do not need access to the website repository. To rebrand a deployment,
    replace the image data URI, alt text and title in this include and render
    again. For a single client deployment, use a separate copy of the include
    in its build. The default is shared across users.
  - The same branding include embeds the light theme so standalone reports
    need no external stylesheet. Keep its CSS variables aligned with
    `css/styles/tokens.css` on the main site and `site/css/styles/tokens.css`
    in the apps repository. The blue top border follows the apps launcher.
    Keep Community layout rules in `community-dashboard.css`. After rendering,
    check the mobile menu, active tab, filter contrast, card titles and table
    headers at phone and laptop widths. Check Community sections separately
    because Shiny creates them after the initial render.
  - All six Shiny dashboards include `dashboards/loading.html` in the Quarto
    header. Keep it with the dashboard sources when deploying. The standalone
    Talent report has no Shiny session and does not load this include.
    One full-screen Zhuni indicator covers initial load, tab changes and
    filters. Shiny busy and idle events control visibility. `withProgress()`
    changes the stage label without starting a separate chart indicator.
    The Creator Dashboard loads Overview first, then requests lifecycle and audience
    data on demand. See the [dashboard library](../lib/dashboard/README.md)
    for the applied date range and session reuse rules.
    The indicator waits 200 ms before appearing. Once visible it stays up
    until Shiny is idle for 150 ms to cover consecutive updates.
    To check a change, apply filters, open an uncached tab, then revisit it.
    Check that results stay in place, fast updates skip the indicator and a
    validation error remains visible after the indicator clears.
    The centered page indicator rotates captions every 4.5 seconds above the
    actual Shiny stage. Edit `dashboards/assets/loading-messages.js` to pair
    captions with filenames, mark occasional lines with `rare: true` (15%
    combined), or set `enabled` to false for stage labels only. Only the
    selected GIF loads. The original 24px recorder is the fallback.
    Reduced motion keeps static text and a line.
    Deploy the entire `dashboards/assets/` directory with the include. Each
    Shiny setup exposes this directory under `sda-loading`. Keep private
    files out of it. Check a slow refresh for caption changes and verify
    that charts and tables never show a second loading indicator.
  - `dashboards/talent_dashboard/dashboard.qmd` (Shiny) and `index.qmd` (standalone)
    include `laptop-layout.html`. The shared `dashboard_overview_summary()`
    in `r_scripts/lib/dashboard/ui/metrics.R` combines the applied creator,
    dates and four metrics in one card. At 48rem or less of available width
    the strip becomes four rows with right-aligned values. Check that hiding
    revenue works in both layouts and stays hidden when resizing. Quarto stacks
    the Shiny plots below 1440px wide or at most 900px tall. The initial
    applied dates come from the authorized creator's bounds. Confirm the
    label stays unchanged while editing dates and updates on Apply.
    At 390 × 844 and 942 × 768 check both filter states, scroll to Top
    Videos and advance a page. Re-render the QMD to pick up header changes.
    Above 768px wide, Creator Performance,
    Content Strategy, Publishing Schedule and Audience scroll vertically when the viewport
    is under 1440px wide or at most 850px tall. Creator Performance and Publishing
    Schedule stack their cards in one column. Audience keeps plots side by side
    when both fit at 34rem each. Shiny plots inside `renderUI` fill the card
    height above 768px. The Shiny filters start collapsed at 769–1439px.
    After changing the
    Overview row order, check the metric, chart and table selectors in the include.
    At 1366 × 768, toggle filters and scroll each tab to the last card. At
    1920 × 1080, check that Creator Performance and Content Strategy return to
    three columns and Publishing Schedule shows three cards above two.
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
