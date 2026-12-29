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

`ui/snapshot_ranges.R` supplies `dash_ui_snapshot_ranges()` and
`dashboard_bind_snapshot_ranges(input, session, bounds, input_id)`. Pass a
function returning Date values named `min` and `max` for the authorized
selection. The default input is `snapshot_dates`. Community uses
`community_dates` and stream dates. Individual Video uses the selected
video's history. Company and Portfolio span the selected talents. Portfolio
also lists the presets under Period and shows buttons under Custom dates.

Check 7, 30 and 90 inclusive days ending at the latest available date,
including a short history and a selection change. All time restores both
bounds. Creator, Community and Portfolio wait for Apply. Company and
Individual Video follow date edits immediately. Confirm the shared branding
include leaves one frame around each titled metric.

- `data/snapshot_queries.R` selects the latest eligible date for analytics
  and monetary rows independently, after the catalog joins. A video absent
  from that date stays absent. Overview also reads title classifications.
  For PostgreSQL, `dashboard_postgres_latest()` in `data/postgres.R` first
  probes the maximum day in the bounded source using the talent and date
  index. If no rows survive the catalog joins it retries with the maximum
  joined day in the same repeatable-read transaction. Demographics keep
  the joined query. PostgreSQL sessions can reuse an unchanged Apply result as described below.
  To validate, compare ordered rows against the joined query for full,
  bounded, single-day and empty ranges, including different source dates.
  Time the first visit, a second visit and Apply separately. Wait for the
  four values, both plots, populated table and cleared loading indicator.
- `dashboard_creator_tabs()` creates session-local Shiny reactives. Creator
  Performance and topic longevity share one lifecycle calculation. The
  selected history includes the first, last and preceding observations per
  video so the panel can derive whole-history fields and the first delta.
  The selected database supplies the full observation count before out-of-window rows
  are discarded. No lifecycle data is needed for Overview.
- Audience uses separate session reactives in `data/creator_audience.R`.
  The trend and table use the latest eligible demographic day. The map
  starts after the first flush. For live ranges PostgreSQL groups the
  selected views by day and normalized country before returning rows.
  Content Strategy and Publishing Schedule share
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
selector and validates the selected code again before querying the database.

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

Each new Shiny session reloads the talent catalog from the selected database so analytics
snapshot bounds do not remain pinned to the long-running Quarto process's
startup state. While a session remains open, its analytics freshness status refreshes
from that database once per minute and reports the latest available daily snapshot and
the number of tracked videos collected in that snapshot. The date selector
filters the longitudinal `(video_id, snapshot_date)` panel. Cards and rankings
use the latest snapshot in the selected range, lifecycle panels use every
selected daily snapshot, and the overview performance chart retains its
original monthly aggregation. Video publication dates do not control the
dashboard date window.

## Contextual navigation and access audit

The existing [Applications portal](https://apps.sun-dataanalytics.com/)
remains Home. Select the header logo to open All applications in the current
tab. Access dialogs retain a text link. Contextual links open a new tab
without an opener or a referrer. Back to results closes the child tab. If
the browser prevents closing, switch to the original tab. That tab retains
its Shiny session, filters, table state and scroll position. Closing it,
losing the session or reloading it can lose that state. Browser Back follows
the current tab's own history.

| Surface | Access check | Contextual action |
| --- | --- | --- |
| YouTube Analytics | Worker product grant and active creator | Top Videos title opens Video Analytics with snapshot dates |
| Video Analytics | Worker product grant, creator and exact video in the authorized catalog | Open Creator overview or explore a live stream in Community |
| Community Analytics | Worker product grant, active creator and available live video for a stream link | Open a stream in Video Analytics from Overview |
| Company | Trusted headers and explicit company membership | Overview talent summary links to Creator |
| Portfolio | Trusted headers and applied subset of assigned active creators | Talent Comparison table links to Creator |
| Administration | Internal proxy and operator controls | No customer link |

The portal Worker currently maps only the three public analytics products.
Keep Company and Portfolio behind their existing trusted routes. Check
their upstream product restrictions separately before exposing them to
another company. Do not map a company identity to an unrestricted roster.
Access is scoped by product and talent. Individual tabs inherit their product
access. Subscription tiers and individual paid tabs are outside this change.

`auth/navigation.R` builds fixed HTTPS links. The destination treats
`sda_talent`, `sda_video`, `sda_start` and `sda_end` as untrusted selectors.
`sda_from=results` controls the return button only. Keep names, permissions,
credentials and free-text filters out of URLs. IDs and dates can appear
in browser history and request logs. Missing grants, invalid links and
unavailable videos must never redirect to the first available creator or
video. Snapshot dates are intersected with coverage. Community resolves
the selected stream's own calendar day and filters activity and available
videos by ID before computing metrics. Apply expands to the selected stream
dates. A stream date is never used as a snapshot filter.

On the three mapped hosts, `navigation.html` requests `/_sda/navigation` on
load and return. Lock hints are for display. Each destination must validate
access independently, including direct bookmarks. The Worker verifies new
HTTP requests and WebSocket handshakes. Rechecking on return does not revoke
an already open socket in real time. End active sessions for an immediate
revocation. A Cloudflare Access denial before the Worker uses Cloudflare's
own page.

### Deployment and launch checks

1. Preserve the current Worker version, dashboard sources and rendered HTML.
   Deploy the portal Worker from the reviewed navigation release first.
   Verify authenticated, no-store navigation responses on all three hosts.
   Publishing the portal website alone does not deploy this Worker.
2. Ship `load.R`, `auth/navigation.R`, `data/viewer_activity.R`,
   `metrics/company.R`, `ui/{portfolio,portfolio_pages}.R`, the shared
   `navigation.html` and the five updated QMDs as a matched set. Re-render
   through each service and verify the public links. No SQL migration.
3. Run `TZ=UTC Rscript --vanilla r_scripts/tests/test_dashboard_navigation.R`
   and the access, cache, snapshot, individual video and Creator bundle tests.
   In authenticated staging check a single product, multiple products with
   disjoint creators, a second company, a missing record, disabled access,
   expired sign-in and a service outage. Confirm no cross-company data in
   charts, downloads, transcripts or errors. Test desktop and phone widths,
   a sorted second page, exact video selection, two streams on one date,
   changed access on return, keyboard activation and the portal link.
4. For rollback restore the dashboard files and renders before reverting
   the Worker. Preserve Access rules and current grants.

## Company dashboards

Company-level dashboards reuse the creator dashboard's snapshot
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

## PostgreSQL client reads

The creator, community, company, individual video and portfolio Quarto
services can run with `SDA_DASHBOARD_BACKEND=postgres`. DuckDB remains
the default until the serving host is switched. Explicit creator and
community overrides (`SDA_CREATOR_SNAPSHOTS`, `SDA_COMMUNITY_ACTIVITY`)
take precedence. Remove obsolete overrides when deploying all five.
Admin dashboards and standalone reports keep their separate workflows.

The ingestion repository owns migrations 006 through 008. After file and
viewer publication, the analytical DuckDB refresh runs, then
`sda-publish-dashboard.service` copies title results, current classification
status, active mappings and changed full-track sentences into PostgreSQL.
Check that unit for stale labels or cleaned subtitles. The latest audience,
performance, revenue and raw text come from the committed PostgreSQL tables.
The PostgreSQL path never resolves a DuckDB file. Existing access checks
must run before any client-selected query.

1. On the analytics host run `bash bin/linux/setup/activate_dashboard.sh`
   from the Talent Repo as the operator. It verifies reader access before
   adding the nightly post-step. Keep the printed previous release path.
2. Deploy the matching dashboard sources and RPostgres to the Shiny host.
   The reader uses the local PostgreSQL Unix socket by default. For a
   private forwarded Unix socket, set `SDA_DASHBOARD_PG_SOCKET` to its
   directory and `SDA_DASHBOARD_SOCKET_OWNER` to the local process owner.
   Restrict the directory to the service identity. Verify the host key and
   the peer mapping on the analytics host. Never expose the writer or a
   public database port. The reader verifies the database, login and
   read-only setting and fails on connection errors.
3. Run `TZ=UTC Rscript --vanilla r_scripts/tests/check_postgres_dashboard.R`
   as the serving identity with the service environment. This blocks any
   attempt to use the embedded reader. Then set the backend on the target
   service and restart it. Verify an authorized account, a denied selection,
   a deferred tab and a transcript before rolling out the remaining services.
4. For rollback, restore the previous service settings and restart that
   service. Preserve the database and publication history. DuckDB mode
   needs the original shared mount.

### Catalog comparison

Run this in R from the repository root when both sources cover the same
collection window. Each catalog helper closes its own connection.

```r
source("r_scripts/lib/dashboard/load.R")
pg <- dash_data_postgres_catalog()
duck <- dashboard_unified_talent_catalog()
stopifnot(!anyDuplicated(pg$talent_code), !anyDuplicated(duck$talent_code))
stopifnot(setequal(pg$talent_code, duck$talent_code))
pg <- pg[match(duck$talent_code, pg$talent_code), ]
rownames(pg) <- NULL
stopifnot(isTRUE(all.equal(pg, duck)))
```

Both readers use `dash_data_talent_catalog()` in `data/sources.R` for active
talents, publication and snapshot dates, and latest video coverage. The
catalog is internal. Keep the existing session permission intersection and
selection checks before exposing data. Verify the remaining tab queries
and derived tables before switching any dashboard.

## DuckDB access during subtitle backfill

In DuckDB mode, the dashboard data loaders use `dashboard_connect_reader()` in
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

## Engagement and playlist metrics

`data/engagement.R` supplies the field mapping, labels and SQL projections
used by the snapshot reader, individual-video history and client portfolio.
The dashboard loader sources it before the data and metric modules.
Both metric selectors include likes, dislikes, shares, playlist additions,
playlist removals and engaged views. Counts describe the reporting window
ending at each snapshot. Never sum overlapping dates.

The Talent Repo publishes these fields in PostgreSQL migration 009 and
DuckDB version 4. Before migration, missing counts read as unavailable.
The portfolio sums a metric only when every included video has that value
on the snapshot date. Its growth baseline is the first measured snapshot
in the selected range. A recorded zero is valid. Individual-video changes
require measurements on adjacent snapshots.

Run `Rscript r_scripts/tests/test_dashboard_snapshot_filter.R` and
`Rscript r_scripts/tests/test_individual_video_dashboard.R` for older schemas,
new columns, incomplete coverage, measured zeros and cross-talent filtering.
After production publication, reload the dashboard processes and compare a
single eligible video and date with the source before comparing portfolios.

## Session caching and nightly video coverage

Source the complete library through `load.R`. Each server session constructs
its own `dashboard_session_cache()` from `data/cache.R`. Creator, Company,
Community and Portfolio retain the last successful selection per operation.
Access is checked before lookup. The key includes allowed and requested codes,
applied filters and committed source revisions. Portfolio history and content
are separate. Company and Portfolio keep session-only results. Creator and Company reuse the
session catalog until the first 60-second refresh.

PostgreSQL migration 010 in the Talent Repo enables revision tracking.
The existing dashboard publisher owns the video summary. Individual Video
checks freshness and reads coverage within one repeatable-read transaction.
DuckDB and installations without 010 use live queries. If a new analytics
write commits, the live catalog stays in use until the next publication.
Individual Video uses Shiny server-side title search. Company finds the latest
bounded day per creator before retrieving the wide rows.

### Validation and deployment

1. Run `TZ=UTC Rscript --vanilla r_scripts/tests/test_dashboard_cache.R`
   and the PostgreSQL checks above. Compare video IDs, ordering, coverage,
   missing snapshots and latest views before and after a refresh.
2. Deploy the library, import helpers and matching QMDs together. Record the
   prior release and rendered files. Check the actual CT 105 checkout,
   CT 111 `/opt/video-pg/app` and CT 112 `/opt/community-pg/app` separately.
   Re-render each and verify the active service points at that release.
3. Time an authenticated first view, repeat, unchanged Apply and changed
   filters. Confirm denied selections fail and a same-day correction invalidates
   the last result. Test two independent sessions with the same and different
   creators. If queueing persists, compare two warm workers behind session
   affinity, including WebSocket reconnects and server-side selector requests.
   Check memory and authorization before increasing capacity.
4. Restore the previous code and rendered files together for rollback.
   Older readers ignore the optional PostgreSQL tables.

## Nightly Creator tab results

The [nightly integration](../../../bin/linux/analytics/README.md#nightly-creator-performance-and-content-strategy)
runs `r_scripts/run/precompute_creator_tabs.R`. Its private library
`data/creator_publish.R` calls the existing Overview, lifecycle, content, Audience and
chart functions. It checks processing policy before work, between expensive
stages and before publication. It skips paused creators, missing snapshots
and current results. An interrupted write leaves the previous file intact.
A change to the source revision during preparation prevents replacement.

The R-only tab interface is one compressed RDS per creator in
`Processed/pg-client/creator-tabs/<talent_code>.rds`. CT 104 resolves the
DataLake through the project helper. A forwarded reader uses the same
subdirectory of its configured private PostgreSQL socket directory. Keep
the directory at 0700, the files at 0600 and the entire tree outside web
assets. Only trusted code under the shared dashboard identity may write here.
Never load a user-supplied file. When metric or chart semantics change, bump
the version in `dashboard_creator_key()` and rebuild.

Shiny checks authorization before applying the overview selection. The
revision comes from the same repeatable-read transaction as its input data.
`data/creator_precomputed.R` requires exact creator, dates, format version and
source revisions. A session reads the tab bundle when the first dependent tab
opens. It contains lifecycle summaries, age curves, leaders, content and
schedule results and up to nine Plotly payloads in v1. With both migration
011 triggers active, v2 also stores the demographic summary, daily country
totals, trend and animated map payloads and optional country note. Both
Audience and Recommendations reuse these metrics. A later publication or
source revision invalidates the file until the next build. The reader creates widgets
with local dependencies. A Plotly version mismatch uses live rendering of
the prepared metrics. Unavailable or mismatched bundles, DuckDB and custom
ranges use the existing calculations. An open session retains the applied
selection until Apply.

During a collection gap back up the database, private bundles and Creator
checkout including rendered HTML. Apply Talent migration 011 after 010
on CT 104. Run `TZ=UTC Rscript --vanilla r_scripts/run/precompute_creator_tabs.R`
from the Analysis root under the nightly account after the dashboard
publication. Verify v2 and up to 11 charts for eligible creators. Without
011 the builder retains v1 and Audience reads live.

For CT 105 ship `load.R`, `data/{cache,sources,creator_session,creator_precomputed,creator_audience,mart,postgres,snapshot_queries}.R`
and `r_scripts/notebooks/dashboards/talent_dashboard/dashboard.qmd` together.
Re-render through the existing Creator service. Check an authorized creator
against the live functions without the optional prepared argument, then
test a seven-day Apply, a denied selection and a second session. Compare
all five Performance charts, the four Strategy charts and both selectors.
Check the initial tab in both orders because the lifecycle result is shared.
Check the Audience table, trends, daily map frames and Recommendations in
both tab orders. For rollback restore the prior reader, builder and rendered
files together. Leave the additive triggers enabled and rebuild the bundles.

## Overview and Video rollout for Proxmox

The December 27 investigation found storage stalls as well as application work.
Keep the host workload unchanged during the application comparison.

- Deploy the matching Analysis checkout to CT 104 and the dashboard runtimes
  on CT 105 (Creator), 111 (Video) and 112 (Community). Include the complete
  dashboard library and loader, `lib/import_data/viewer_activity.R`, each
  QMD and the shared `loading.html`. Preserve previous source, service settings
  and rendered artifacts. Re-render and restart each service through its
  existing release process. Check the effective checkout and configured socket.
- Verify migration 010 and its source triggers, 011 for Audience, and 012's
  raw subtitle and chat indexes on CT 104. No new migration or timer is needed.
  Run `TZ=UTC Rscript --vanilla r_scripts/tests/check_postgres_dashboard.R`
  against a published database. Check a chat-only and a cleaned video, transcript
  search, exports, chart jumps, empty results, draft filters and all deferred tabs.
- The existing nightly step above now writes `creator-tabs/<code>.overview.rds`
  independently of the tab file. It contains the full default selection and
  the source frames needed by later tabs. A current tab file alone does not
  skip Overview preparation.
- To include Community, set `SDA_COMMUNITY_PRECOMPUTE=1` on the CT 104 nightly
  step and CT 112 reader. First verify private storage and available capacity.
  Expose only the required `community-overview/<code>.rds` directory beneath
  the configured socket directory to the reader, preferably read-only. Match
  the dashboard account and 0700/0600 permissions above. These files contain
  per-viewer activity and names needed by deferred views. Keep them out of
  web roots and logs. Measure nightly duration, memory and disk pressure.
  The default covers the creator's chat bounds, one minimum message, all
  streams and the existing 16-video overlap limit. Stream links use bound SQL
  predicates. Details still load on demand.
- Run the existing precompute command after publication, repeat to verify
  skips, and compare the files with live selections. `data/overview.R` checks
  format 1, exact dates, code and revision. Change the format in both writer
  and reader when inputs or metrics change. Missing, corrupt, custom-range
  and stale results fall back to live computation. After a database restore
  or socket repoint, retire old bundles and restart workers before serving.
- For rollback disable Community preparation on both hosts, restore the
  previous sources, settings and rendered files together, and restart.
  The previous reader ignores the additional Overview files.

### Cache and timing checks

The trusted proxy and active-catalog intersection still establish grants per
session. A new session reloads its talent catalog. Every cache call checks
the supplied grants before reuse. The worker shares serialized data for
Creator Overview, Community Overview, Video catalog and Video history across
sessions with identical allowed codes, selected codes, operation, database,
socket, filters and revision. Nightly files contain creator-scoped data only
and are read after the same access check. No browser widgets or session
registries enter this cache. Video matches the selected ID against the
authorized catalog and caches full history before date filtering.

`data/cache.R` keeps up to 16 entries and 64 MiB per R process, evicting
least recently used entries. Larger results retain session reuse. Set
`SDA_DASHBOARD_SHARED_CACHE=0` to disable worker sharing. Missing publications,
paused codes and DuckDB use live reads. Creator and Community check the
revision again after live computation before caching. `data/video_cache.R`
reads the revision and rows in one repeatable-read transaction. Transcript
sources lack revision triggers and stay live. SQL retains deterministic
source numbering and R performs the final chronological sort.

Set `SDA_DASHBOARD_TIMINGS=1` on test workers to log stage names and elapsed
milliseconds. Inspect catalog, connection, revision, lookup, bundle, compute,
query, preparation, chart and transcript stages where applicable. Hit markers
distinguish session, shared and nightly results. Nested times overlap.
Creator engagement and rankings, Community landscape and Video interval
change wait for the first Shiny flush with their data.

In an authorized browser console enable local User Timing marks with
`sessionStorage.setItem("sdaTimings", "1")` and reload. Inspect
`performance.getEntriesByType("mark").filter(m => m.name.startsWith("sda."))`.
Times start at navigation. Compare connection, receipt, populated frames and
transcript row draws. Frames approximate paint, so confirm chart interaction
manually. Clear with `sessionStorage.removeItem("sdaTimings")` and reload.
Do five or more fresh sessions, reloads and revisits per fixed selection on
each release during quiet and busy periods. Record median, worst, publication,
cache outcome and host disk pressure without emails, URLs or tokens.
Check revoked and disjoint grants, same-day corrections and changed filters.

### Local benchmark on December 27

Synthetic PostgreSQL 17, private socket, UTC, seven timed calls per case
after warm-up. Each call used a fresh selection cache within one R process.
The baseline used 14502d7 or the unchanged live loader. Values are median
and worst elapsed milliseconds. They exclude sign-in, talent catalog startup,
browser rendering and production storage contention.

| Server stage | Baseline | Nightly file or cold miss | Worker hit |
| --- | ---: | ---: | ---: |
| Creator Overview, 1,200 videos, one day | 773 / 1024 | 35 / 52 | 19 / 22 |
| Community Overview, 120,000 activity rows | 1040 / 1290 | 314 / 427 | 110 / 261 |
| Community stream, 100 matched rows | 872 / 1096 | 116 / 166 | 11 / 13 |
| Video catalog, 1,200 titles | 22 / 39 | 26 / 53 | 12 / 13 |
| Video history, one snapshot | 15 / 16 | 20 / 25 | 12 / 17 |
| Chat-only transcript, 20,000 messages | 106 / 134 | 101 / 142 | Live only |

The first two rows use nightly files with sharing disabled in the middle
column. Video misses include revision checks and cache insertion. Their
cost increased slightly. Transcript timing was mixed. Results matched the
live data after ignoring the old R row names on the filtered stream.
