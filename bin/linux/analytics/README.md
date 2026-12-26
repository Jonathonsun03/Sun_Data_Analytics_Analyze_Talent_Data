# Daily analytics

`run_daily_analytics.sh` is the single post-collection orchestrator for
durable derived analytics in this repository. The nightly Talent Repo ingestion
service invokes it only after the full collection and DataLake-to-lakehouse
reconciliation finish successfully.

The current pipeline refreshes viewer activity and engagement profiles from the
canonical unified DuckDB. Its output relations are:

- `analysis.viewer_video_activity`
- `analysis.viewer_profiles`
- `analysis.global_viewer_profiles`
- `analysis.company_viewer_profiles`

Run it from the repository root:

```bash
# Source/count validation; no database writes.
bin/linux/analytics/run_daily_analytics.sh --dry-run

# Transactionally publish all registered derived relations.
bin/linux/analytics/run_daily_analytics.sh --execute
```

The wrapper loads the repository `.env`, requires `TALENT_DATALAKE_ROOT` or
`TALENT_DATA_ROOT`, and writes logs plus a concurrency lock under
`<Talent DataLake root>/Logs/daily_analytics/`.

## Adding an analysis

Keep an analysis independently executable in `r_scripts/run/` or
`py_scripts/run/`. In `run_daily_analytics.sh`, add a small named
`run_<analysis>()` function, then register it with one `run_step` call in
`run_pipeline()` in dependency order. A failing step stops the pipeline and
causes the invoking nightly systemd service to fail visibly; previously
published relations remain protected by each publisher's own transaction.

## Protected PostgreSQL viewer rollback

Run `bash bin/linux/analytics/check_viewer_writer.sh --dry-run` from the
analytics checkout to stage the R dependencies, parse the release and
resolve the DataLake, DuckDB and pause controls outside the checkout.
The wrapper sets `TALENT_REPO_ROOT` to the staged directory for this
check and to the protected release for systemd. Neither needs Git metadata
or a copy of the operator's .env.
Use `--install-rollback` in tmux after migrations 006 and 007. The operator
authenticates with sudo before staging. A root-owned release under
`/opt/sda-viewer.*` runs as sda_writer in a transient systemd unit with
the existing ingestion path settings. The only writable DataLake area
is a fresh private scratch directory under Processed. The wrapper
neither schedules a job nor enables the PostgreSQL dashboard readers.

Allow the first run to read the canonical DuckDB without a competing writer.
The rollback generates WAL. Wait for the four table checks, confirmation
that the original counts returned and the run ID is absent, and exit zero.
Keep the printed release path for the next deployment step. If interrupted,
check the unit and inspect any reported scratch directory before cleanup.
See the [publisher guide](../../../r_scripts/lib/duckdb/README.md#postgresql-viewer-refresh).

## PostgreSQL nightly cutover

Run `bash bin/linux/analytics/activate_postgres.sh --dry-run` as jonathon
on analytics-base-py313. The installer checks the protected releases,
mount, existing timer, systemd graph and read-only input plan. In tmux,
use `--activate` for the one-time sudo installation. This release pins
the rollback-tested viewer directory /opt/sda-viewer.6fT8rGMy and
ingestion release /opt/sda-release.QBfFgGVr. Review and update those
pins if deploying a newer release. The script creates private scratch
space with an ACL for sda_writer, briefly stops the existing timer,
adds only new unit files, verifies the effective commands and restarts
the same timer. It leaves existing overrides in place. An interrupted
installation before timer restart attempts to remove its added units and
restore the original timer. Check timer state after any failure.

The first scheduled run writes live data. Inspect
`systemctl status talent_analytics_nightly.service` and
`sudo journalctl -u talent_analytics_nightly.service -I --no-pager`
for the run ID, four viewer counts and DuckDB commit. Check the individual
worker journals for failed steps. A successful installation alone does
not verify the first collection. The dashboard connection settings and
worker schedules outside the nightly service are unchanged.

### Service sequence

Keep the existing `talent_analytics_nightly.timer` at midnight America/New_York.
The two .in files in config/systemd are deployment candidates. They do
nothing in the checkout. Do not install them alongside an independent timer.

The installer takes four ingestion units from Talent Repo and renders `sda-publish-viewers.service.in` as `sda-publish-viewers.service`
with @RELEASE@ set to the absolute root-owned /opt/sda-viewer.* release
that passed rollback. Set @SCRATCH@ to the private scratch directory
with a scoped ACL for sda_writer under Processed on the configured DataLake, outside
the temporary rollback workspace. Resolve Processed from the parent of
TALENT_DATA_ROOT in /opt/sda-writer/paths.env. Keep the R checkout and
company mapping protected. A new mapping requires a new verified release.

The candidate `talent_analytics_nightly.service.d/zz-postgresql.conf.in`
installs as zz-postgresql.conf after the current drop-ins. It clears
the old collection command and DuckDB post-step. Only the two fixed
systemctl invocations run with elevated privileges. They wait for the
system oneshots in order, keeping the existing nightly unit active for
the backup check. The file unit first pulls in catalog collection,
catalog publication and file collection. A failure stops the chain.
Viewer publication runs as sda_writer. The final command runs as jonathon
and calls Talent Repo's `sync_lakehouse.sh --refresh-duckdb`. It reads
the committed PostgreSQL catalog, changed source rows and viewer results,
updates the existing DuckDB and refreshes the dashboard mart. The original
DuckDB viewer calculation stays disabled in this sequence. If PostgreSQL
publication fails, later steps are skipped and the last DuckDB snapshot
remains available. After retrying a failed viewer publication, run the
DuckDB refresh separately. A DuckDB refresh failure does not undo the
PostgreSQL commits.

Before activation, verify recovery, writer rollback and the read-only
`--refresh-duckdb --dry-run` plan. The preflight checks the installed writer for
`--apply-catalog-input` before collection. If absent, refresh the protected
package with the Talent Repo `deploy_postgres_writer.sh --install-catalog-check`
procedure. A successful staging dry run alone leaves /opt/sda-writer unchanged.

Let the first approved production ingestion publish viewer data automatically.
After it completes, use the reader to compare all four counts with that
run's output, verify the completed run ID and check frozen talent rows
before switching the community dashboard. Compare
catalog metadata at the same collection cutoff. Investigate differences
that persist after catch-up, keeping paused results frozen. Verify the
rendered units and effective command order before arming the timer.
Check the nightly and individual service journals after the first run.
To revert, pause the timer, wait for workers to finish and reconcile
missed inputs into DuckDB before removing the candidate drop-in,
reloading systemd and resuming the original schedule.

## PostgreSQL dashboard clients

The first successful production retry finished on 15 December at 14:42 UTC.
After migration 008 in the Talent Repo, the nightly service also starts
`sda-publish-dashboard.service` as a synchronous post-step. Its failure leaves
the previous labels and cleaned transcripts readable. Check the four counts
and run the [client check](../../../r_scripts/lib/dashboard/README.md#postgresql-client-reads)
before enabling the client backend.

On the analytics host, `bash bin/linux/analytics/dashboard_socket.sh` installs
a lingering user socket and systemd socket proxy for the Shiny container.
This deployment requires the same kernel, the same shared HDD and the same
mapped jonathon UID in both containers. The private directory is
`Processed/pg-client` (0700) and the socket is `.s.PGSQL.5432` (0600).
PostgreSQL evaluates the proxy's local peer as jonathon, whose only mapped
database login is sda_reader. No TCP listener or stored database password
is needed. Treat access to this OS account as access to the entire reader.
Use the socket directory for SDA_DASHBOARD_PG_SOCKET and jonathon for
SDA_DASHBOARD_SOCKET_OWNER. Check service access from CT 105 separately.
If reverting, restore the client settings first and then on CT 104 run
`systemctl --user disable --now sda-dashboard-reader.socket` and
`systemctl --user stop sda-dashboard-reader.service`.

## Nightly Creator Performance and Content Strategy

CT 104 can prepare the common full-history selection once after the PostgreSQL
dashboard publisher. This uses the same R code as Shiny and migration 010's
read-only revision information. No new writer role, database migration or
timer is required. The existing nightly service runs the extra command as
jonathon. An optional cache failure is logged and does not block the subtitle
handoff. Inspect the journal for skipped creators and stale data.

From the Analysis checkout as the analytics operator, check the mount, reader,
control settings and existing publication, then run the first build.

```bash
TZ=UTC Rscript --vanilla r_scripts/tests/test_creator_precomputed.R
TZ=UTC Rscript --vanilla r_scripts/run/precompute_creator_tabs.R
```

Run again to verify that current creators are skipped. Check that CT 105's
service account sees the same private `creator-tabs` directory under
`SDA_DASHBOARD_PG_SOCKET`. Verify the current dashboard publisher finishes
before this step, the nightly unit is inactive, and HOME points to the
analytics account. Preserve any prior drop-in. From the repository root
install the candidate on CT 104 with administrator access.

```bash
drop=talent_analytics_nightly.service.d/zzzz-creator-tabs.conf
sudo install -m 0644 "config/systemd/$drop" "/etc/systemd/system/$drop"
sudo systemctl daemon-reload
systemctl show talent_analytics_nightly.service -p User -p ExecStartPost
```

Confirm that the Creator command follows `sda-publish-dashboard.service`.
Do not restart ingestion for this deployment. Check the next nightly journal
and verify the published files match the new revision. Deploy the matching
[Creator reader](../../../r_scripts/lib/dashboard/README.md#nightly-creator-tab-results)
to CT 105. To roll back, restore the previous Creator reader and rendered
document, remove only the new drop-in or restore its predecessor, then reload
systemd. The previous PostgreSQL publisher needs no changes.
