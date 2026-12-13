# Creator Dashboard Library

The creator dashboard library is organized by responsibility. Dashboard
entrypoints should source only `load.R`, which loads shared dependencies and
dashboard modules in an explicit order.

## Layout

- `data/`: source access, filtering, and final dashboard-data assembly
- `auth/`: trusted Cloudflare Access headers and per-session talent authorization
- `metrics/`: domain-specific summary and metric preparation
- `recommendations/`: recommendation schema, domain rules, and story assembly
- `ui/`: reusable tables, cards, empty states, and other HTML components
- `adapters/`: dashboard-specific adapters around reusable report plots
- `load.R`: the composition root and public loading entrypoint

Reusable plot implementations live under `r_scripts/lib/plots/domains/`.
Adapters may select data, handle dashboard empty states, and apply
dashboard-specific Plotly or card formatting, but should not become a second
plot library.

## Creator Dashboard loading

The Shiny entrypoint `r_scripts/notebooks/dashboards/talent_dashboard/dashboard.qmd`
authorizes the selected talent before reading data. Its applied-data reactive
calls `dashboard_creator_overview()` in `data/creator_session.R`. That result
holds the applied talent and dates. Subsequent reads use that selection,
even when the user has edited the sidebar without clicking Apply.

`ui/snapshot_ranges.R` sets the editable dates to the last 7, 30 or 90
calendar days, including the selected talent’s latest available snapshot.
Ranges stop at the earliest available date. All time restores both bounds.
Check that the dates change immediately and plots refresh only on Apply.

- `data/snapshot_queries.R` selects the latest eligible date for analytics
  and monetary rows independently, after the catalog joins. A video absent
  from that date stays absent. Overview also reads title classifications.
- `dashboard_creator_tabs()` creates session-local Shiny reactives. Creator
  Performance and topic longevity share one lifecycle calculation. The
  selected history includes the first, last and preceding observations per
  video so the panel can derive whole-history fields and the first delta.
  DuckDB supplies the full observation count before out-of-window rows
  are discarded. No lifecycle data is needed for Overview.
- Audience reads the latest selected demographic snapshot and the selected
  daily geography rows. Content Strategy and Publishing Schedule share
  content summaries. Recommendations reuses content and audience results.
  Applying filters invalidates these results together.
- `data/snapshot_metrics.R` contains shared metric preparation. Standalone
  reports still use `build_creator_dashboard_data()` in `data/assemble.R`
  and the full history. Keep the report and Shiny snapshot definitions in sync.

For a local check, compare Overview cards, plots and rankings for the default
range and a historical end date. Open Creator Performance, Content Strategy,
Audience and Recommendations, then revisit Creator Performance. Check that
the second visit reuses results and that Apply refreshes them. Compare the
same dates against the full assembly, including videos missing on the last day.

## Reading the dashboard mart

The ingestion repository owns lakehouse schema version 3. Its nightly
`sync_lakehouse.py` publishes `mart.geography_daily` (one country per talent
and day) and `mart.video_lifecycle` (one observed day per video). The
interactive loader checks `mart.input_versions` and `mart.pending` for the
applied talent and domain on first use. Missing or changed data falls back
to the scoped clean queries, including on pre-migration databases.
No client session writes to DuckDB.

`data/mart.R` reads only the requested dates. The lifecycle rows supply
video age, daily cumulative views and revenue, first and last dates, first
values and whole-history counts. The dashboard resolves classifications
once per selected video. The shared Bundle E functions still compute recent
and prior growth, launch windows, flags and curves for the applied range.
The geography query supplies the existing estimated-view metric, preserving
daily map frames and recommendation definitions. Standalone reports use
the full source path.

After publication compare the outputs of `dashboard_creator_audience()`
and `dashboard_creator_lifecycle()` with the clean queries for a full range,
a bounded range and one day. Run `test_dashboard_snapshot_filter.R` to
check the missing, stale and current paths. Run the ingestion repository's
`bin/linux/datalake/sync_lakehouse.sh --mart-only --dry-run` to check for
pending work. An already open session re-reads on Apply.

## Creator Performance and Content Strategy

- `adapters/lifecycle_payload.R` groups compatible momentum markers within a
  panel and legend group, preserving per-point sizes and tooltip text. Age
  curves use a Plotly hover template only when the original suffix can be
  reconstructed from whole-number coordinates and the group name.
- `adapters/content_selection.R` builds lazy topic and tag reactives from one
  prepared video table. Instantiate `dashboard_strategy_selections()` in the
  session with the authorized applied-data reactive. Changing a dropdown
  filters existing rows. Applying a new dataset invalidates both results.
- Run `Rscript --vanilla r_scripts/tests/test_dashboard_plot_performance.R`
  from the repository root. Also check `test_dashboard_access.R`,
  `test_dashboard_snapshot_filter.R` and `test_bundle_e_video_summary.R` in
  the same directory. Compare marker sizes and legends, curve hover text and
  both selector tables before and after changing the applied window.

For a client release, verify the running service and checkout against the
client URL. The CT 105 reference in `py_scripts/lib/talent_lifecycle/README.md`
is historical deployment context. Establish the running revision and rollback
point first. Ship the Shiny source, its includes and the complete matching
library tree, including both new adapters referenced by `load.R`. Re-render
through the existing Quarto service. Verify access and the two tabs through
the authenticated client route with a large permitted history. Publishing
the standalone HTML does not update Shiny.

`metrics/viewer_activity.R` contains viewer-chat summaries that are not tied to
one dashboard: talent-level engagement counts, video activity summaries, and
participant tables. Other analysis workflows may source these functions.

`data/viewer_activity.R` assembles the date-scoped data used by the separate
chatter community dashboard. That application uses the same fail-closed access
context as the creator dashboard and validates its selected talent before each
lakehouse query.

`metrics/community_layers.R` groups the shared viewer activity by the
date-scoped community layer and main title topic. `adapters/community_layers.R`
renders the aggregate Plotly Sankey; the dashboard supplies the full table.

## Naming

Filenames use their layer and domain rather than repeating `dashboard_`; the
parent directory already provides that context. Existing function names are
temporarily retained as the public API during the structural refactor.

New or renamed functions should put responsibility immediately after the
dashboard namespace, for example `dash_data_*`, `dash_metric_*`, `dash_rec_*`,
`dash_ui_*`, or `dash_plotly_*`. General plotting helpers should identify their
return type with suffixes such as `_prep`, `_ggplot`, `_plotly`, `_table`, or
`_card`.

## Dashboard authorization

The interactive dashboard defaults to fail-closed production authorization.
Cloudflare's permissions Worker must provide `X-SDA-Verified-Email` and
`X-SDA-Allowed-Talent-Codes` on every proxied dashboard request. The Shiny
session intersects those exact codes with `catalog.talents` before rendering the
selector and validates the selected code again before querying DuckDB.

The sidebar mounts the talent dropdown immediately, then the Shiny session
replaces its loading option with only the authorized talent choices after the
client connection is ready. The first authorized selection triggers the initial
dashboard load; later filter changes continue to use the Apply filters button.
Missing or invalid authorization leaves the control empty and does not fall
back to the full talent catalog.

`r_scripts/notebooks/dashboards/individual_videos/dashboard.qmd` uses the same
session access context. Its video selector lists every catalog video for the
authorized talent by title, and its analytics-history and full-transcript
queries are constrained by both `talent_code` and `video_id`. The transcript
view reads canonical streamer subtitles and chat messages without applying the
analytics snapshot date filter.

Each new Shiny session reloads the talent catalog from DuckDB so analytics
snapshot bounds do not remain pinned to the long-running Quarto process's
startup state. While a session remains open, its analytics freshness status refreshes
from DuckDB once per minute and reports the latest available daily snapshot and
the number of tracked videos collected in that snapshot. The date selector
filters the longitudinal `(video_id, snapshot_date)` panel. Cards and rankings
use the latest snapshot in the selected range, lifecycle panels use every
selected daily snapshot, and the overview performance chart retains its
original monthly aggregation. Video publication dates do not control the
dashboard date window.

## Company dashboards

Company-level dashboards reuse the creator dashboard's unified-DuckDB snapshot
semantics. `data/company.R` selects the latest available snapshot inside the
requested window separately for each selected talent, ensuring that cumulative
video metrics are never summed across daily snapshots. `metrics/company.R`
prepares company totals and the publication, topic, reference, and
collaboration summaries used by
`r_scripts/notebooks/dashboards/company_dashboard/dashboard.qmd`.

Company membership is explicit rather than inferred from talent names. Update
`config/dashboard/company_talents.csv` with one row per company/talent pair;
the loader validates every code against active `catalog.talents` rows.

For an explicit local-only preview, set both development mode and a narrow list
of test codes:

```bash
export DASHBOARD_AUTH_MODE=development
export DASHBOARD_DEV_ALLOWED_TALENT_CODES=LEI3,AVA1
export DASHBOARD_DEV_EMAIL=local@example.com
```

Production never falls back to all talents when the trusted headers are absent.

## Client portfolio

The [portfolio dashboard](../../notebooks/dashboards/portfolio_dashboard/README.md)
uses the session's assignments across companies. Source `load.R` as usual.

- `ui/portfolio.R` owns session choices, applied filters, cards and exports.
- `data/portfolio.R` validates the entire selection and loads read-only daily
  aggregates from the analytics and monetary snapshots. The content tab loads
  latest classified observations on demand through the same permission check.
- `metrics/portfolio.R` defines metric choices, growth, weights, comparisons,
  contribution and paired statistics.
- `adapters/portfolio.R` builds trends, rankings and animated scatter traces.
- `ui/portfolio_pages.R` binds the five pages to shared session reactives.

## DuckDB access during subtitle backfill

The dashboard data loaders use `dashboard_connect_reader()` in
`r_scripts/lib/duckdb/db_connect.R` and disconnect on exit. Independent readers
can share the file. A direct writer excludes other processes until it closes.
Only opening a reader retries lock conflicts, after 100, 200 and 400 ms.
The final error propagates. No SQL runs twice. The waits block the Shiny
process briefly, so keep them bounded.

For a failed or slow refresh, compare the dashboard server's lock messages
(requesting PID and holder PID when available) with the [backfill journal](../subtitle_backfill/README.md#diagnosing-database-contention).
Run `Rscript --vanilla r_scripts/tests/test_duckdb_concurrency.R` from the
repository root for an independent-process test on a temporary file.

Keep production on direct connections. In an isolated DuckDB 1.5.4 pilot
(R package 1.5.4.3), Quack's stateless query returned the analytics rows
during a write, but attached reads lost the catalog schema and an R data
frame insert into an attached main table survived DBI rollback. Require
schema-qualified reads and independently verified rollback before considering
a service transition.
