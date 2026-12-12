# Talent Portfolio

Serve the client dashboard from the repository root with the shared dashboard
dependencies and a readable unified talent lakehouse.

```bash
quarto serve r_scripts/notebooks/dashboards/portfolio_dashboard/dashboard.qmd
```

For a localhost preview, use the development environment variables in the
[dashboard library README](../../../lib/dashboard/README.md). Production uses
the verified email and assigned talent codes supplied by the permissions Worker.
The selector starts with every assigned active talent. Select all, clear, add,
or remove talents and choose a period and format, then use **Apply filters**.
The roster affects this view only. Presets count back from the latest snapshot
available to the account. The default is 90 calendar days.

## Reading the pages

- **Overview** sums each talent's latest available snapshot. The combined trend
  uses dates with the chosen metric for every contributing talent. Switch to
  the talent lines to see independent histories. Published counts catalog
  releases within the inclusive date window in UTC. Average views divides
  recorded views by the number of videos with measured views.
- **Talent Comparison** ranks levels, changes and percentage growth. Dates
  show each talent's first and last matching snapshots. Counts and revenue
  describe the tracked library on each date. Changes can include additions,
  removals and revisions to that library. Release frequency counts the 28 days
  ending at each snapshot, including dates before the selected window.
- **Growth & Momentum** shows change since the initial snapshot, percentage
  growth, an index starting at 100, or change divided by elapsed calendar days.
  Growth rates and indices require a positive baseline. Change requires two
  dates. Contribution divides each change by the sum of observed changes.
  Negative contributions are possible. Zero total change leaves shares blank.
- **Plot Builder** plays through dates with at least one complete pair.
  Faint paths connect each talent's observations. A missing pair hides the
  moving point on that date. Latest mode uses each talent's final snapshot.
  Statistics use matched pairs within talents over time or across talents in
  latest mode. Pearson correlation requires variation and at least three pairs.
- **Content Performance** groups each talent's latest snapshot by format, most
  recent title classification, collaboration flag or publishing weekday. Mix
  is the percentage of that talent's videos in the group. Retention and view
  duration use view weights. Revenue per thousand views uses videos with both
  revenue and views. Monetary totals sum recorded amounts in the dashboard's
  reporting currency. Missing measures are excluded from sums and averages.

Tables on comparison, growth and content pages include exports. Presentation
controls follow the creator dashboard. The Quarto source keeps the five page
layouts together so the shared sidebar and per-session server apply to all tabs.

## Checks

Use a development session with multiple assigned codes. Confirm initial totals
against each talent's latest matching snapshot, then remove one talent and
apply a shorter window. Check that counts, rankings, downloads, and chart
legends follow the selection. Play the scatter timeline and switch to latest
mode. A one-day window should retain levels and omit growth. Verify a session
without assignments sees no talent choices and that the data helper rejects
a selection containing any unassigned code before opening DuckDB.
