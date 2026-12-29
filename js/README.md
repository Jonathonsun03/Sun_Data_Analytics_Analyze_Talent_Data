# Shared JavaScript

This directory contains browser-side components shared by R notebooks,
Python-generated reports, and direct HTML pages.

## Layout

- `vendor/`: pinned third-party browser libraries and their licenses.
- `lib/`: reusable project-owned JavaScript components.
- `styles/`: styles for those components.

`lib/viewer_activity_network.js` exposes
`SunDataNetwork.renderViewerActivityNetwork(element, data, options)`. The
renderer accepts ordinary node and link objects, so callers do not need to be
written in R. See the function's JSDoc block for the data contract.

`lib/community_shape.js` adds reusable community-layer, engagement-landscape,
and audience-overlap renderers. These complement the node-link graph with
full-population and adjacency-matrix views that remain readable for large
chatter communities. The node-link and overlap components provide searchable
multi-video selectors without requiring a server-side application.

`lib/video_explorer.js` uses a compact, dictionary-encoded activity payload to
offer every video in the selected data scope. It materializes only the checked
videos into the requested view, keeping large catalogs usable. Its shared
picker supports title search, date presets and custom ranges, primary-topic and
normalized-keyword facets, removable filter chips, and explicit batch selection
of matching streams. Filtering the option list does not silently change the
current chart selection. The 1 week, 30 days and 90 days presets count
inclusive UTC calendar days ending on the latest stream in the picker.
All time clears the date restriction, including for undated streams.

The alluvial and chatter--stream heatmap controls also provide a search-first
chatter picker. It begins in automatic mode with the highest-engagement users
for the selected streams, provides paginated browsing and name search across
the complete chatter catalog, and supports inclusive minimum/maximum filters
for message count or stream attendance in the selected or full observed scope.
Results can be ordered by activity or name in either direction, jumped to by
page number, and selected or deselected one page at a time. Manual selection
remains bounded, and the automatic ranking can be restored after exploration.

`lib/chatter_relationship_views.js` reuses that payload and selector for two
coordinated relationship views: an individual-chatter alluvial chart and a
chatter--stream heatmap. The alluvial view conserves attendance or message flow
through the stream layer; the heatmap can order rows by participation-pattern
similarity. Dashboard callers may request the compact heatmap layout to reduce
label margins and row height without changing the full report presentation.

D3 is vendored locally so generated reports remain reproducible and usable
without a CDN. Update the filename and the matching dependency version in
`r_scripts/lib/plots/domains/audience/viewer_activity.R` when upgrading D3.

## Community dashboard layout

`lib/community_layout.js` loads before the D3 renderers. Its
`SunDataLayout.shape` observes Overview containers. The explorer entrypoints
`publish` and `explorer` coordinate a single applied dataset, including when
Shiny inserts the outputs out of order. Only the first visible render chooses
the narrow defaults. `redrawOnResize` redraws a chart without rebuilding its
pickers. The overlap renderer reuses its computed matrix on resize.

The dashboard supplies the scoped typography, container queries and frame
styles in `community-dashboard.css`. Standalone reports retain their original
dataset registry and sizing. The dashboard README describes browser validation.
