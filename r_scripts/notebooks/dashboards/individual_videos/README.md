# Individual Video Dashboard

## Goal

This dashboard lets an authorized talent inspect one video's performance across
the available daily analytics snapshots. It is a focused complement to the
creator dashboard: the viewer selects a permitted talent, one of that talent's
videos, and one metric at a time.

Talent, video, and snapshot dates are global controls. The single-metric
selector appears on the Performance page, while the Plot Builder keeps its own
independent X and Y variable selectors.

All catalog videos for an authorized talent remain selectable by title. A video
that has not received an analytics snapshot yet returns a clear empty state
rather than being silently omitted.

The Plot Builder places the X and Y selectors beside the chart when space
allows and stacks them on narrow displays. It retains a muted
full-history path and provides a Plotly snapshot slider that animates the
highlighted observation through the selected date window. The panel below the chart
also reports descriptive statistics for both variables and their paired
snapshot correlation.

Each selected variable displays its definition directly below the selector.
These definitions are centralized in the shared metric metadata and follow the
[YouTube Analytics metric definitions](https://developers.google.com/youtube/analytics/metrics),
with an additional note describing how the daily snapshot is interpreted in
this dashboard.

The Transcript page loads the full available text for the selected video from
`text.subtitle_sentence_units` (cleaned full-track sentences), falling back to
raw `text.subtitle_units` when no cleaned sentences exist, and includes
`text.chat_messages`. A yellow notice above the table identifies raw fallback,
chat-only results, or missing transcripts. These notices stay within the Full
Video Transcript panel. Selecting a video without transcript or chat removes
the previous table and its export controls. The page merges streamer subtitles and live chat chronologically and displays only the
speaker, video-relative timestamp, and dialogue. Transcript loading is scoped
to the authorized talent and video and is independent of the analytics
snapshot date range.

Above the table, one dual-axis time-series chart groups the selected video's
transcript data into one-minute windows. Its left axis shows chat messages per
minute; its right axis shows non-overlapping streamer subtitle coverage in
seconds per minute. This lets a viewer compare chat peaks with sustained
streamer dialogue while preserving their native units.
Clicking a chart point returns the transcript table to chronological order,
opens the page containing the first line at or after that video time, and
briefly highlights that line.

## Authorization

The dashboard uses the shared fail-closed authorization helpers in
`r_scripts/lib/dashboard/auth/access.R`. A session can only list talents in its
`X-SDA-Allowed-Talent-Codes` entitlement. Video catalog and history queries are
parameterized by both the authorized talent code and selected video ID, so a
browser-supplied video ID cannot cross talent boundaries.

## Metric semantics

- The selected date range filters analytics snapshots, not video publication
  dates.
- Views, watch time, revenue, and subscriber measures are displayed as the
  cumulative values recorded in each snapshot.
- Average view duration, average view percentage, and CPM are snapshot-level
  averages or rates.
- The interval chart divides change since the prior visible snapshot by the
  elapsed days. It does not imply that growth was uniform within the interval.
- The first available snapshot may occur after publication. The dashboard does
  not treat that first observed value as launch-day performance.

The video-age, cumulative-change, and elapsed-day approach follows the shared
Bundle E longitudinal report helpers while keeping dashboard-specific queries,
metric selection, and display adapters in the dashboard library.

## Local preview

Set development mode and a deliberately narrow set of talent codes:

```bash
export DASHBOARD_AUTH_MODE=development
export DASHBOARD_DEV_ALLOWED_TALENT_CODES=LEI3
export DASHBOARD_DEV_EMAIL=local@example.com

quarto serve dashboard.qmd --browser
```

Production must continue to use the trusted Cloudflare headers documented in
`r_scripts/lib/dashboard/README.md`.

The selector searches authorized titles on the server. Verify selection of
the first video, a title outside the initial suggestions and a video without
snapshots. Switch creator and check that old suggestions disappear. See the
[video coverage rollout](../../../lib/dashboard/README.md#session-caching-and-nightly-video-coverage).

## Layout and transcript validation

Deploy `video-layout.html` beside `dashboard.qmd` together with the matching
`r_scripts/lib/dashboard/adapters/individual_video.R`. Re-render through the
existing Video service. The include overrides Quarto's equal-height grid
tracks so each tab scrolls with its content. Keep chart heights independent
of table row counts.

Check the four tabs at laptop and phone widths. Use a long video title,
a flat three-day series and a video with at least two pages of messages.
Check the snapshot column labels, Plot Builder slider, transcript search
and export, and a chart click that jumps to a later page and highlights the
corresponding row. On phones, the speaker and timestamp sit above the text.
Validate that changing to a video without text removes prior results.

The PostgreSQL indexes for per-video raw subtitle and chat reads are
installed separately with Talent repository migration 012. Consult
`sql_scripts/lakehouse/README.md` there for installation and verification.
Time a first visit on a video that lacks cleaned sentences to exercise both
lookups. Keep access limited to the authorized creator and selected video.
