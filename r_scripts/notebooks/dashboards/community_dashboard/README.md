# Chatter Community Dashboard

`dashboard.qmd` is the authenticated Quarto/Shiny application for exploring
observed live-chat communities. It remains separate from the creator analytics
dashboard because its filters use stream dates and its interactive D3 payloads
have a different performance profile from analytics-snapshot reporting.

The application reuses the shared viewer-activity loaders and visualization
components. Its Overview, Chatter Flows, Community Layers, Participation, Audience Overlap, and
Methodology pages are ordinary top-level dashboard tabs that all use one
applied talent, stream-date window, and minimum message threshold.

The Community Layers tab aggregates every observed chatter in that scope by
layer, main title topic, tag, and stream. One flow unit is one chatter
attending one stream; it is split evenly over that stream's tags. Its Plotly
Sankey groups smaller topics, tags, and streams. Layer checkboxes default to
Drop-in, Returning, and Regular. The cross tab shows attendance counts for
every main topic by selected layer. Missing main topics are Unclassified, and
streams without mapped tags are Untagged.
The page registers Plotly's browser bundle as an HTML dependency so the
server-rendered Sankey can initialize in deployed Quarto sessions. Only
plotly-main is preloaded; the legacy typedarray polyfill is unnecessary in
supported browsers and can fail with GLOBAL undefined.
The dashboard script preserves the datepicker alias when Shiny exposes only
bsDatepicker, allowing Bootstrap Datepicker 1.9's ready callback to run.
Production services must set LANG=C.UTF-8 and LC_ALL=C.UTF-8 so Plotly can
process non-ASCII stream titles and labels.

## Responsive charts

The D3 charts measure their own containers. Below 600 CSS pixels, Chart options
opens the stream and chatter pickers and chart controls. Chatter Flows and
Participation start with five streams and ten automatically ranked chatters.
Overlap starts with five streams. Wider starting selections are 10/24, 10/20
and 12 streams respectively. Resizing preserves the current selection.
Participation keeps a 780 px frame cap and scrolls for larger selections.
Chatter Flows keeps a 540 px minimum inside its own scrolling frame.
Tap a cell or node for details. The Overview bars and landscape resize in place.

Community Layers uses the same layer palette as Overview. Automatic shows
Layers → Topics below 840 px of available width and the full diagram otherwise.
Choose any adjacent pair or Full diagram explicitly to override this choice.
Tags remain grouped by topic, so a tag may appear more than once. Stage changes
reuse the aggregated attendance. The table always covers all selected layers.

The visual system uses a compact 260-pixel filter rail, a single horizontal summary bar, navy
typography, selective blue accents, and flat analytical sections. The page is
the primary vertical scroll container; chart frames retain horizontal overflow
only when preserving readable labels requires it at narrow widths.

The summary combines the applied talent, selected period, message total, and
three audience metrics in one reactive output. It opts out of Quarto's fill
layout so its content reserves space before Community Layers. The stylesheet
is registered as an HTML dependency, allowing Shiny to serve it from its
resource directory (a plain relative Quarto CSS link returned 404 in previews).

## Authorization

Production authorization fails closed. The trusted Cloudflare permissions
proxy must provide both headers on every request:

- `X-SDA-Verified-Email`
- `X-SDA-Allowed-Talent-Codes`

The application intersects the exact allowed codes with active talents before
populating the selector and validates the selected talent again before every
community-data load. A browser-supplied talent code cannot broaden access.

For an explicit local-only preview, use the same development settings as the
creator dashboard:

```bash
export DASHBOARD_AUTH_MODE=development
export DASHBOARD_DEV_ALLOWED_TALENT_CODES=LEI3,AVA1
export DASHBOARD_DEV_EMAIL=local@example.com
```

## Run locally

From the repository root:

```bash
RENV_CONFIG_AUTOLOADER_ENABLED=FALSE \
  quarto serve \
  "$PWD/r_scripts/notebooks/dashboards/community_dashboard/dashboard.qmd" \
  --host 127.0.0.1 \
  --port 3841
```

Do not expose the application port directly. Put it behind the same
authenticated permissions proxy used by the creator dashboard.

## Loading and validation

Overview uses the authorized creator's chat bounds on first load. It reads
activity, available streams and community shape. The first detail tab loads
classifications for the applied selection. Explorer views share one reactive,
while layer attendance runs only when requested. Compare the deferred results
with `dashboard_load_community_data()` using its default eager mode. Verify an
empty period, a draft filter change and a new Apply on every tab. The session
cache and optional PostgreSQL migration are described in the
[dashboard library](../../../lib/dashboard/README.md#session-caching-and-nightly-video-coverage).


The first visible explorer output publishes the JSON once per applied scope.
The session owns the publication registry. The other explorer tabs reference
the same browser data and maintain independent controls. Deploy the dashboard,
the shared JS directory, the Plotly adapter and the R viewer activity helper
together. The shared component entrypoints are in `js/README.md`.

For a browser check, open Participation first at 320 or 390 px. Verify that
all five columns fit, tap a cell, open Chart options and deselect one stream.
Resize to 900 and 1440 px and back. Confirm four streams remain selected.
Visit the remaining tabs, change Flow stages, and verify only chart frames or
tables scroll sideways. Inspect Shiny WebSocket messages for one
`SunDataLayout.publish` per applied selection that uses an explorer. Apply a
new scope and verify counts refresh. Check a fresh desktop session separately
to exercise the larger starting selections.
